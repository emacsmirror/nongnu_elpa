;;; hermes-dashboard-transport.el --- Dashboard transport for Hermes  -*- lexical-binding: t; -*-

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

;; Spawn-owned dashboard/TUI JSON-RPC WebSocket transport skeleton.  This
;; module owns process/WebSocket/request state and emits only normalized
;; `hermes-transport' events to its callback.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'url)
(require 'url-parse)
(require 'url-util)
(require 'hermes-transport)
(require 'hermes-promise)
(require 'hermes-dashboard-api)

(declare-function websocket-open "ext:websocket")
(declare-function websocket-send-text "ext:websocket")
(declare-function websocket-send "ext:websocket")
(declare-function make-websocket-frame "ext:websocket" t t)
(declare-function websocket-frame-text "ext:websocket")
(declare-function websocket-close "ext:websocket")

(defgroup hermes-dashboard-transport nil
  "Dashboard/TUI transport for Hermes Agent."
  :group 'hermes)

;;; Options

(defcustom hermes-dashboard-transport-command "hermes"
  "Hermes Agent command used to start the dashboard transport.
Resolved at spawn time: a bare name is searched on variable `exec-path',
with ~/.local/bin/hermes as a fallback."
  :type 'string)

(defcustom hermes-dashboard-transport-start-mode 'remote
  "How dashboard transport startup chooses between spawn and remote attach.
`remote' (the default) always attaches to an externally managed dashboard,
including one on a loopback address, and never starts a replacement.
`spawn' always starts a local dashboard process.
`auto' spawns when `hermes-dashboard-transport-url' is a loopback address and
attaches remotely otherwise."
  :type '(choice (const :tag "Auto" auto)
                 (const :tag "Spawn local dashboard" spawn)
                 (const :tag "Attach to remote dashboard" remote)))

(defcustom hermes-dashboard-transport-connect-retries 100
  "Attempts to open the dashboard WebSocket while a spawn cold-starts.
Retries are scheduled asynchronously, so this budget never blocks Emacs; it
only bounds how long a never-arriving dashboard is tried before its readiness
fails.  With the default `hermes-dashboard-transport-connect-retry-delay' of
0.1s this is a 10-second window, ample for a local dashboard to bind its port
while surfacing a dead dashboard far sooner than the old 45-second budget."
  :type 'integer)

(defcustom hermes-dashboard-transport-connect-retry-delay 0.1
  "Seconds to wait between dashboard WebSocket connection attempts."
  :type 'number)

(defcustom hermes-dashboard-transport-spawn-connect-timeout 120
  "Seconds to keep connecting while a spawned dashboard process is alive.
A spawned dashboard can need far more than ten seconds to bind its port:
under load, or on the first start after an update, when it may rebuild its
web UI or install dependencies first.  Its exit still fails startup at once,
so this does not delay reporting a dead dashboard.  Attaching to an
external dashboard keeps `hermes-dashboard-transport-connect-retries'.  Nil
disables the extension.

This keeps the dashboard alive, not the requests queued behind it: a request
sent during startup still expires after
`hermes-dashboard-transport-request-timeout'.  A start longer than that can
therefore fail the first message even though the dashboard comes up."
  :type '(choice (const :tag "No extension" nil) number))

(defcustom hermes-dashboard-transport-ready-timeout 15
  "Seconds to wait for `gateway.ready' after the WebSocket opens.
Use nil to skip this wait.  The dashboard accepts the WebSocket before the TUI
gateway is ready to process JSON-RPC requests, so callers must not submit the
first request until the ready event arrives."
  :type '(choice (const :tag "Do not wait" nil) number)
  :group 'hermes-dashboard-transport)

(defcustom hermes-dashboard-transport-request-timeout 30
  "Seconds before an unanswered dashboard request is rejected.
A pending JSON-RPC request whose response never arrives would otherwise leak
its callbacks forever.  Ordinary requests use this timeout; `prompt.submit'
uses at least 1800 seconds because its response can span a full agent turn.
Use nil to disable per-request timeouts."
  :type '(choice (const :tag "No timeout" nil) number)
  :group 'hermes-dashboard-transport)

(defvar hermes-dashboard-transport-request-owner nil
  "Identity attached to requests for scoped cancellation by their caller.")

(defvar hermes-dashboard-transport-request-lossless-result nil
  "Non-nil requests lossless results at request registration.
Supported methods are `delegation.status', `subagent.list', `process.list',
`profiles.list', `session.list', `session.create', `session.title',
`session.active_list', and `agents.list'.
Bind this around the
typed RPC invocation together with its request owner.  Inventory callers also
bind a 10-second `hermes-dashboard-transport-request-timeout', even if the
ordinary timeout is nil.  Registration captures options before readiness.
Other requests and notifications keep their legacy decoding.
See `hermes-transport-json-parse-lossless' for the result representation.")

(defcustom hermes-dashboard-transport-idle-close-delay nil
  "Seconds to keep a shared dashboard client alive after its last reference.
When the last chat buffer detaches, the shared WebSocket and any spawned
dashboard are kept warm for this many seconds so reopening a chat reuses the
connection instead of reconnecting and re-authenticating.  nil closes the
client immediately on the last release."
  :type '(choice (const :tag "Close immediately" nil) number)
  :group 'hermes-dashboard-transport)

(defcustom hermes-dashboard-transport-heartbeat-interval nil
  "Seconds between keepalive pings on the shared dashboard WebSocket.
websocket.el answers server pings but never initiates one, so a long-lived
shared socket can be dropped by an idle proxy or load balancer.  A number sends
a WebSocket ping frame this often once the gateway is ready; nil disables the
heartbeat (a dropped socket is then rebuilt lazily on the next request)."
  :type '(choice (const :tag "No heartbeat" nil) number)
  :group 'hermes-dashboard-transport)

(defcustom hermes-dashboard-transport-reconnect-max-attempts 10
  "How many times to reconnect the shared socket after an unexpected close.
While at least one chat buffer is attached, a dropped socket is reopened with
exponential backoff up to this many times before the client is given up and torn
down.  Brief ready/close cycles share this budget; it resets only after
`hermes-dashboard-transport-reconnect-stable-period' or a manual reconnect.
nil or 0 disables proactive reconnect; a dropped socket is then rebuilt
lazily on the next request instead."
  :type '(choice (const :tag "No proactive reconnect" nil) integer)
  :group 'hermes-dashboard-transport)

(defcustom hermes-dashboard-transport-reconnect-base-delay 1.0
  "Seconds before the first shared-socket reconnect attempt.
Each further attempt doubles the delay up to
`hermes-dashboard-transport-reconnect-max-delay'."
  :type 'number
  :group 'hermes-dashboard-transport)

(defcustom hermes-dashboard-transport-reconnect-max-delay 30
  "Maximum backoff in seconds between shared-socket reconnect attempts."
  :type 'number
  :group 'hermes-dashboard-transport)

(defcustom hermes-dashboard-transport-reconnect-stable-period 30
  "Seconds continuously ready before resetting the reconnect budget.
A brief `gateway.ready' handshake does not replenish attempts."
  :type 'natnum
  :group 'hermes-dashboard-transport)

;;; Subscribers

(defun hermes-dashboard-transport-subscribe (client fn &optional retire)
  "Register FN as an event subscriber on CLIENT and return an opaque token.
A new subscriber owns no session, so it receives untagged connection-level
broadcast events until
`hermes-dashboard-transport-subscribe-session' binds the token to a live session
id.  Optional RETIRE is called without arguments after connection ownership
retires, even when stopping emits no event.  It must revalidate its local owner.
With FN nil, observe retirement only, without participating in event routing."
  (let ((token (gensym "hermes-dashboard-sub-")))
    (puthash token (list :fn fn :session-id nil :retire retire)
             (hermes-dashboard-transport-client-subscribers client))
    token))

(defun hermes-dashboard-transport--session-owner-token
    (client session-id &optional excluded)
  "Return a live token owning SESSION-ID on CLIENT, except EXCLUDED."
  (cl-loop for token being the hash-keys of
           (hermes-dashboard-transport-client-subscribers client)
           for record = (gethash token
                                 (hermes-dashboard-transport-client-subscribers
                                  client))
           when (and (not (eq token excluded))
                     (equal (plist-get record :session-id) session-id))
           return token))

(defun hermes-dashboard-transport-subscribe-session (client token session-id)
  "Bind subscriber TOKEN on CLIENT to live SESSION-ID.
Events tagged with SESSION-ID then route to TOKEN's function alone; other tokens
stop receiving them.  Re-binding moves TOKEN to the new SESSION-ID."
  (when-let* ((record (gethash token
                               (hermes-dashboard-transport-client-subscribers
                                client))))
    (unless (plist-get record :fn)
      (error "Retirement-only subscription cannot own a session"))
    (let ((index (hermes-dashboard-transport-client-session-index client)))
      (when-let* ((previous (plist-get record :session-id)))
        (when (eq (gethash previous index) token)
          (if-let* ((owner (hermes-dashboard-transport--session-owner-token
                            client previous token)))
              (puthash previous owner index)
            (remhash previous index))))
      (plist-put record :session-id session-id)
      (when session-id
        (puthash session-id token index)))))

(defun hermes-dashboard-transport-unsubscribe (client token)
  "Remove subscriber TOKEN from CLIENT."
  (let ((subscribers (hermes-dashboard-transport-client-subscribers client))
        (index (hermes-dashboard-transport-client-session-index client)))
    (when-let* ((record (gethash token subscribers)))
      (when-let* ((session-id (plist-get record :session-id)))
        (when (eq (gethash session-id index) token)
          (if-let* ((owner (hermes-dashboard-transport--session-owner-token
                            client session-id token)))
              (puthash session-id owner index)
            (remhash session-id index))))
      (remhash token subscribers))))

(defun hermes-dashboard-transport-set-subscriber-fn (client token fn)
  "Replace subscriber TOKEN's function with FN on CLIENT, keeping its session.
With FN nil, clear its session ownership and observe retirement only.
Return TOKEN on success, or nil when TOKEN is not registered on CLIENT."
  (when-let* ((record (gethash token
                               (hermes-dashboard-transport-client-subscribers
                                client))))
    (when (and (null fn) (plist-get record :session-id))
      (hermes-dashboard-transport-subscribe-session client token nil))
    (plist-put record :fn fn)
    token))

(defun hermes-dashboard-transport--event-session-id (event)
  "Return EVENT's session id, or nil."
  (and (listp event) (plist-get event :session-id)))

(defun hermes-dashboard-transport--session-subscriber-fns (client session-id)
  "Return live subscriber functions bound to SESSION-ID on CLIENT."
  (when-let* ((token (gethash
                      session-id
                      (hermes-dashboard-transport-client-session-index client)))
              (record (gethash
                       token
                       (hermes-dashboard-transport-client-subscribers client))))
    (list (plist-get record :fn))))

(defun hermes-dashboard-transport--deliver (fn event)
  "Call subscriber FN with EVENT, demoting any error so delivery continues.
A throwing subscriber must not starve the other buffers sharing the socket or
perturb shared transport state from inside a status broadcast."
  (with-demoted-errors "Hermes dashboard subscriber error: %S"
    (funcall fn event)))

(defun hermes-dashboard-transport--broadcast-event (client event)
  "Send EVENT to every subscriber function on CLIENT."
  (maphash (lambda (_token record)
             (when-let* ((fn (plist-get record :fn)))
               (hermes-dashboard-transport--deliver fn event)))
           (hermes-dashboard-transport-client-subscribers client)))

(defun hermes-dashboard-transport--event-subscribers (client)
  "Return CLIENT's subscriber records that participate in event routing."
  (let ((subscribers (hermes-dashboard-transport-client-subscribers client)))
    (when (hash-table-p subscribers)
      (seq-filter (lambda (record) (plist-get record :fn))
                  (hash-table-values subscribers)))))

(defun hermes-dashboard-transport--sole-subscriber-fn (client)
  "Return CLIENT's only unbound subscriber function, or nil."
  (let ((subscribers (hermes-dashboard-transport--event-subscribers client)))
    (when (= (length subscribers) 1)
      (let ((record (car subscribers)))
        (unless (plist-get record :session-id)
          (plist-get record :fn))))))

(defun hermes-dashboard-transport--dispatch-event (client event)
  "Route EVENT to CLIENT's subscribers by session id.
Tagged events go only to their live session owners and are dropped when no
owner remains.  A sole unbound subscriber is the legacy bootstrap case and may
receive the tagged event; with multiple subscribers an unowned tag is dropped.
Untagged events broadcast.  With no event subscribers, fall back to
CLIENT's legacy callback for single-callback callers."
  (let ((subscribers (hermes-dashboard-transport--event-subscribers client)))
    (if subscribers
        (if-let* ((session-id
                   (hermes-dashboard-transport--event-session-id event)))
            (let ((fns (hermes-dashboard-transport--session-subscriber-fns
                        client session-id)))
              (if fns
                  (mapc (lambda (fn)
                          (hermes-dashboard-transport--deliver fn event))
                        fns)
                (when-let* ((fn
                             (hermes-dashboard-transport--sole-subscriber-fn
                              client)))
                  (hermes-dashboard-transport--deliver fn event))))
          (hermes-dashboard-transport--broadcast-event client event))
      (hermes-dashboard-transport--deliver
       (hermes-dashboard-transport-client-callback client) event))))

(defvar hermes-dashboard-transport--clients (make-hash-table :test #'equal)
  "Hash of endpoint key to the shared dashboard client serving that endpoint.
One client -- one WebSocket and one authentication -- is shared by every chat
buffer attached to the same dashboard endpoint.")

(defun hermes-dashboard-transport--client-viable-p (client)
  "Return non-nil when CLIENT may retain or acquire shared ownership."
  (and (hermes-dashboard-transport-client-p client)
       (not (hermes-dashboard-transport-client-stopping-p client))))

(defun hermes-dashboard-transport--client-start-mode (client)
  "Return CLIENT's concrete endpoint start mode, or nil."
  (pcase (and (hermes-dashboard-transport-client-p client)
              (hermes-dashboard-transport-client-endpoint-key client))
    (`(spawn . ,_) 'spawn)
    ((pred stringp) 'remote)))

(defun hermes-dashboard-transport--unregister-client (client)
  "Remove CLIENT from the shared registry when it is still the registered one."
  (when-let* ((key (hermes-dashboard-transport-client-endpoint-key client)))
    (when (eq (gethash key hermes-dashboard-transport--clients) client)
      (remhash key hermes-dashboard-transport--clients))))

;;; Process spawn and environment

(defun hermes-dashboard-transport--command (host port &optional command)
  "Return dashboard startup argv for HOST, PORT, and optional COMMAND."
  (let ((program (or command hermes-dashboard-transport-command)))
    (list (or (executable-find program)
              (let ((local (expand-file-name "~/.local/bin/hermes")))
                (and (equal program "hermes") (file-executable-p local) local))
              program)
          "dashboard" "--no-open" "--tui" "--isolated"
          "--host" host "--port" (number-to-string port))))

(defun hermes-dashboard-transport--env-name (entry)
  "Return ENTRY's environment variable name."
  (car (split-string entry "=" t)))

(defun hermes-dashboard-transport--without-dashboard-env (environment)
  "Return ENVIRONMENT without dashboard transport overrides."
  (cl-remove-if
   (lambda (entry)
     (member (hermes-dashboard-transport--env-name entry)
             '("HERMES_DASHBOARD_SESSION_TOKEN" "HERMES_DASHBOARD_TUI")))
   environment))

(defun hermes-dashboard-transport--environment (token &optional base-environment)
  "Return dashboard process environment with TOKEN injected.
Use BASE-ENVIRONMENT when non-nil, otherwise start from `process-environment'."
  (append (hermes-dashboard-transport--without-dashboard-env
           (or base-environment process-environment))
          (list (concat "HERMES_DASHBOARD_SESSION_TOKEN=" token)
                "HERMES_DASHBOARD_TUI=1")))


(defun hermes-dashboard-transport--resolved-start-mode
    (mode host remote-url)
  "Return concrete start mode for MODE, HOST, and REMOTE-URL."
  (pcase (or mode hermes-dashboard-transport-start-mode)
    ('spawn 'spawn)
    ('remote 'remote)
    ('auto (if (or (and (stringp remote-url)
                        (not (string-empty-p (string-trim remote-url))))
                   (not (hermes-dashboard-transport--loopback-host-p host)))
               'remote
             'spawn))
    (_ (user-error "Unknown Hermes dashboard start mode: %S" mode))))

;;; Startup helpers

(defun hermes-dashboard-transport--start-event (host port _token)
  "Return a redacted dashboard startup status event for HOST and PORT."
  (list :type 'status
        :event "dashboard.starting"
        :status "starting"
        :content (format "Starting Hermes dashboard on %s:%d" host port)
        :url (hermes-dashboard-transport--redacted-websocket-url host port)))

(defun hermes-dashboard-transport--remote-connect-event (redacted-url)
  "Return remote dashboard connecting status event for REDACTED-URL."
  (list :type 'status
        :event "dashboard.connecting"
        :status "connecting"
        :content (format "Connecting to Hermes dashboard at %s" redacted-url)
        :url redacted-url))

(defun hermes-dashboard-transport--settle-on-ready (client event)
  "Dispatch startup EVENT again as settled once CLIENT becomes ready.
The chat shows EVENT as an active row keyed by its `:event'.  Left active, the
row takes the outcome of the turn that started the dashboard, so interrupting
that turn would mark a dashboard that started fine as failed."
  (when-let* ((ready (hermes-dashboard-transport-client-ready-promise client)))
    (hermes--promise-then
     ready
     (lambda (_value)
       (hermes-dashboard-transport--dispatch-event
        client (plist-put (copy-sequence event) :status "ready"))))))

(defun hermes-dashboard-transport--remote-connected-event (redacted-url)
  "Return remote dashboard connected status event for REDACTED-URL."
  (list :type 'status
        :event "dashboard.connected"
        :status "connected"
        :content (format "Connected to Hermes dashboard at %s" redacted-url)
        :url redacted-url))

(defun hermes-dashboard-transport--generate-token ()
  "Return a dashboard session token backed by 32 cryptographic random bytes."
  (secure-hash 'sha256 (hermes-dashboard-transport--random-bytes 32)))

(defun hermes-dashboard-transport--pick-port ()
  "Return an available loopback TCP port."
  (let ((server (make-network-process
                 :name "hermes-dashboard-port-probe"
                 :server t
                 :host "127.0.0.1"
                 :service t
                 :noquery t)))
    (unwind-protect
        (cadr (process-contact server))
      (delete-process server))))

(defun hermes-dashboard-transport--plist-remove (plist property)
  "Return PLIST with PROPERTY removed."
  (let (result)
    (while plist
      (let ((key (pop plist))
            (value (pop plist)))
        (unless (eq key property)
          (setq result (plist-put result key value)))))
    result))

(defun hermes-dashboard-transport--default-make-process (&rest plist)
  "Start a process from PLIST, honoring the private :env key."
  (let ((process-environment (or (plist-get plist :env) process-environment)))
    (apply #'make-process
           (hermes-dashboard-transport--plist-remove plist :env))))

;;; WebSocket lifecycle

(defun hermes-dashboard-transport--require-websocket ()
  "Load websocket.el or signal a clear user error."
  (unless (require 'websocket nil t)
    (user-error "Install websocket.el to use Hermes dashboard transport")))

(defun hermes-dashboard-transport--redacted-websocket-name (url redacted-url)
  "Return process name for URL redacted as REDACTED-URL."
  (cons (format "websocket to %s" url)
        (format "websocket to %s" redacted-url)))

(defun hermes-dashboard-transport--call-with-redacted-websocket-state
    (url redacted-url thunk)
  "Call THUNK while redacting URL as REDACTED-URL in websocket.el-visible state.
The session token must ride in URL's query string -- the gateway only reads it
there, since browsers cannot set WebSocket request headers -- and websocket.el
derives both the connection's process name and the websocket object's stored
URL from it.  Redaction must therefore happen at creation time: Emacs process
names are immutable once created, and the websocket struct's URL slot is
read-only, so neither can be rewritten after the fact.  That is why all three
creation points (`make-network-process', `open-network-stream', and
websocket.el's `websocket-inner-create') are interposed for the duration of
THUNK rather than cleaned up afterward."
  (let* ((names (hermes-dashboard-transport--redacted-websocket-name
                 url redacted-url))
         (token-name (car names))
         (safe-name (cdr names))
         (make-network-process-function (symbol-function 'make-network-process))
         (open-network-stream-function (symbol-function 'open-network-stream))
         (websocket-inner-create-function (symbol-function 'websocket-inner-create)))
    (cl-letf (((symbol-function 'make-network-process)
               (lambda (&rest plist)
                 (when (equal (plist-get plist :name) token-name)
                   (setq plist (plist-put plist :name safe-name)))
                 (apply make-network-process-function plist)))
              ((symbol-function 'open-network-stream)
               (lambda (name buffer host service &rest args)
                 (apply open-network-stream-function
                        (if (equal name token-name) safe-name name)
                        buffer host service args)))
              ((symbol-function 'websocket-inner-create)
               (lambda (&rest plist)
                 (when (equal (plist-get plist :url) url)
                   (setq plist (plist-put plist :url redacted-url)))
                 (apply websocket-inner-create-function plist))))
      (funcall thunk))))

(defun hermes-dashboard-transport--current-websocket-p (client websocket)
  "Return non-nil when WEBSOCKET is CLIENT's current WebSocket."
  (eq websocket (hermes-dashboard-transport-client-websocket client)))

(defun hermes-dashboard-transport--reset-readiness (client)
  "Install a fresh pending readiness promise on CLIENT.
After the first connection reaches `gateway.ready' the readiness promise is
resolved.  An unexpected socket loss clears `ready-p' but leaves that promise
resolved, so `hermes-dashboard-transport--when-ready' would fire immediately
for requests issued during reconnect -- sending against a closed socket.
Replacing the promise with a pending one ensures those requests wait for the
replacement socket's `gateway.ready'."
  (setf (hermes-dashboard-transport-client-ready-promise client)
        (hermes--promise-make)))

(defun hermes-dashboard-transport--normalized-error-message (client message)
  "Return redacted dashboard error MESSAGE for CLIENT."
  (hermes-dashboard-transport--redact-secret
   (or message "Hermes dashboard request failed")
   (hermes-dashboard-transport--client-secrets client)))

(defun hermes-dashboard-transport--call-request-callback
    (client method callback value)
  "Call CLIENT's METHOD CALLBACK with VALUE, containing errors and quits.
A settled request callback is not a protocol failure.  Retain only its method
and condition class in Messages: condition data can contain private payloads."
  (condition-case err
      (funcall callback value)
    ((error quit)
     (hermes-dashboard-transport--attempt
      #'message "Hermes dashboard %s callback failed (%s)"
      (hermes-dashboard-transport--normalized-error-message client method)
      (if (eq (car err) 'quit) "quit" "error")))))

(defun hermes-dashboard-transport--reject-pending-request
    (client request message)
  "Reject one pending REQUEST on CLIENT with normalized MESSAGE."
  (let ((method (plist-get request :method))
        (reject (plist-get request :reject)))
    (if reject
        (hermes-dashboard-transport--call-request-callback
         client method reject message)
      (hermes-dashboard-transport--emit-error client message method))))

(defun hermes-dashboard-transport--pending-requests (client)
  "Return CLIENT's pending request plists."
  (let (requests)
    (when-let* ((pending (hermes-dashboard-transport-client-pending client)))
      (maphash (lambda (_id request) (push request requests)) pending))
    (nreverse requests)))

(defun hermes-dashboard-transport--reject-pending-requests
    (client message)
  "Reject and clear every pending request on CLIENT with MESSAGE.
Return non-nil when any pending request had no reject callback and therefore
emitted its own transport error event."
  (let ((message (hermes-dashboard-transport--normalized-error-message
                  client message))
        (pending (hermes-dashboard-transport-client-pending client))
        (requests (hermes-dashboard-transport--pending-requests client))
        emitted-unhandled)
    (when (hash-table-p pending)
      (clrhash pending))
    (dolist (request requests)
      (hermes-dashboard-transport--cancel-request-timer request)
      (unless (plist-get request :reject)
        (setq emitted-unhandled t))
      (hermes-dashboard-transport--reject-pending-request
       client request message))
    emitted-unhandled))

(defun hermes-dashboard-transport--startup-cancel-setter
    (client expected next &optional owner-current-p)
  "Replace CLIENT's EXPECTED cancellation handle with NEXT.
OWNER-CURRENT-P gates acquisition.  Stale release owns only its exact handle."
  (when (and (or (null expected) (functionp expected))
             (if next
                 (and (functionp next)
                      (hermes-dashboard-transport--native-owner-current-p owner-current-p))
               (functionp expected))
             (eq (hermes-dashboard-transport-client-startup-cancel client) expected))
    (setf (hermes-dashboard-transport-client-startup-cancel client) next)))

(defun hermes-dashboard-transport--stop-snapshot
    (client message event &optional single-event-p)
  "Return plain teardown data captured from CLIENT for MESSAGE and EVENT.
SINGLE-EVENT-P omits request-derived error events."
  (let* ((pending (hermes-dashboard-transport-client-pending client))
         (requests (and (hash-table-p pending)
                        (hermes-dashboard-transport--pending-requests client)))
         (subscribers (hermes-dashboard-transport-client-subscribers client))
         subscriber-fns retirement-fns)
    (when (hash-table-p subscribers)
      (maphash (lambda (_token record)
                 (when (functionp (plist-get record :fn))
                   (push (plist-get record :fn) subscriber-fns))
                 (when (functionp (plist-get record :retire))
                   (push (plist-get record :retire) retirement-fns)))
               subscribers))
    (let* ((message (hermes-dashboard-transport--normalized-error-message
                     client message))
           (fallback (and (null subscriber-fns)
                          (hermes-dashboard-transport-client-callback client))))
      (list :message message :requests requests
            :retirement-fns retirement-fns
            :ready (hermes-dashboard-transport-client-ready-promise client)
            :event-fns (or subscriber-fns (and (functionp fallback)
                                                (list fallback)))
            :events
            (append (and event
                         (list (plist-put (copy-sequence event)
                                          :content message)))
                    (and (not single-event-p)
                         (cl-loop for request in requests
                                  unless (functionp (plist-get request :reject))
                                  collect (list :type 'error :event "jsonrpc.error"
                                                :content message
                                                :method (plist-get request :method)))))
            :startup (hermes-dashboard-transport-client-startup-cancel client)
            :idle (hermes-dashboard-transport-client-idle-timer client)
            :heartbeat (hermes-dashboard-transport-client-heartbeat-timer client)
            :websocket (hermes-dashboard-transport-client-websocket client)
            :process (hermes-dashboard-transport-client-process client)))))

(defun hermes-dashboard-transport--attempt (function &rest args)
  "Call FUNCTION with ARGS, containing both ordinary errors and quit."
  (condition-case nil
      (apply function args)
    ((error quit) nil)))

(defun hermes-dashboard-transport--clear-table (table)
  "Clear and return TABLE when it is a hash table."
  (when (hash-table-p table)
    (clrhash table)
    table))

(defun hermes-dashboard-transport--detach-stop (client)
  "Commit CLIENT's terminal state and detach all live ownership."
  (let ((pending (hermes-dashboard-transport-client-pending client))
        (subscribers (hermes-dashboard-transport-client-subscribers client))
        (session-index (hermes-dashboard-transport-client-session-index client)))
    (clrhash (hermes-dashboard-transport-client-server-requests client))
    (setf (hermes-dashboard-transport-client-server-requests-capability client) nil
          (hermes-dashboard-transport-client-declines-not-shown-p client) nil)
    (cl-incf (hermes-dashboard-transport-client-generation client))
    (cl-incf (hermes-dashboard-transport-client-process-generation client))
    (setf (hermes-dashboard-transport-client-stopping-p client) t
          (hermes-dashboard-transport-client-ready-p client) nil
          (hermes-dashboard-transport-client-reconnecting-p client) nil
          (hermes-dashboard-transport-client-refcount client) 0
          (hermes-dashboard-transport-client-websocket client) nil
          (hermes-dashboard-transport-client-process client) nil
          (hermes-dashboard-transport-client-startup-cancel client) nil
          (hermes-dashboard-transport-client-idle-timer client) nil
          (hermes-dashboard-transport-client-heartbeat-timer client) nil
          (hermes-dashboard-transport-client-token client) nil
          (hermes-dashboard-transport-client-auth-token client) nil
          (hermes-dashboard-transport-client-secrets client) nil
          (hermes-dashboard-transport-client-websocket-url client) nil
          (hermes-dashboard-transport-client-credential-kind client) nil
          (hermes-dashboard-transport-client-credential-reusable-p client) nil
          (hermes-dashboard-transport-client-callback client) nil
          (hermes-dashboard-transport-client-session-id client) nil
          (hermes-dashboard-transport-client-stored-session-id client) nil)
    (hermes-dashboard-transport--attempt
     #'hermes-dashboard-transport--unregister-client client)
    (setf (hermes-dashboard-transport-client-pending client)
          (hermes-dashboard-transport--clear-table pending)
          (hermes-dashboard-transport-client-subscribers client)
          (hermes-dashboard-transport--clear-table subscribers)
          (hermes-dashboard-transport-client-session-index client)
          (hermes-dashboard-transport--clear-table session-index))))

(defun hermes-dashboard-transport--run-stop-effects (snapshot)
  "Run captured terminal SNAPSHOT effects independently."
  (mapc #'hermes-dashboard-transport--attempt
        (plist-get snapshot :retirement-fns))
  (when (functionp (plist-get snapshot :startup))
    (hermes-dashboard-transport--attempt (plist-get snapshot :startup)))
  (dolist (timer (append (list (plist-get snapshot :idle)
                               (plist-get snapshot :heartbeat))
                         (mapcar (lambda (request) (plist-get request :timer))
                                 (plist-get snapshot :requests))))
    (when timer
      (hermes-dashboard-transport--attempt #'cancel-timer timer)))
  (when-let* ((websocket (plist-get snapshot :websocket)))
    (when (fboundp 'websocket-close)
      (hermes-dashboard-transport--attempt #'websocket-close websocket)))
  (when-let* ((process (plist-get snapshot :process)))
    (hermes-dashboard-transport--attempt #'delete-process process))
  (dolist (terminal-event (plist-get snapshot :events))
    (dolist (fn (plist-get snapshot :event-fns))
      (hermes-dashboard-transport--attempt fn terminal-event)))
  (dolist (request (plist-get snapshot :requests))
    (when (functionp (plist-get request :reject))
      (hermes-dashboard-transport--attempt
       (plist-get request :reject) (plist-get snapshot :message))))
  (when-let* ((ready (plist-get snapshot :ready)))
    (hermes-dashboard-transport--attempt
     #'hermes--promise-reject ready (plist-get snapshot :message))))

(defun hermes-dashboard-transport-stop
    (client &optional message event single-event-p)
  "Terminally release CLIENT's dashboard resources and pending requests.
MESSAGE is redacted before teardown and reported to request reject callbacks.
Optional EVENT is delivered after detachment with the same redacted content.
SINGLE-EVENT-P suppresses duplicate events for requests without reject
callbacks."
  (when (hermes-dashboard-transport-client-p client)
    (let ((snapshot (hermes-dashboard-transport--stop-snapshot
                     client (or message "Hermes dashboard transport stopped")
                     event single-event-p)))
      (hermes-dashboard-transport--detach-stop client)
      (hermes-dashboard-transport--run-stop-effects snapshot)
      client)))

(defun hermes-dashboard-transport-stop-all (&optional message)
  "Stop every shared dashboard client and return the number stopped.
MESSAGE is forwarded to `hermes-dashboard-transport-stop'."
  (let ((clients
         (delete-dups
          (cl-remove-if-not
           #'hermes-dashboard-transport-client-p
           (hash-table-values hermes-dashboard-transport--clients)))))
    (mapc (lambda (client)
            (hermes-dashboard-transport-stop client message))
          clients)
    (length clients)))

;;; Reconnect

(defun hermes-dashboard-transport--reconnect-current-p (client generation attempt)
  "Return non-nil if CLIENT still owns GENERATION and ATTEMPT.
Retire an otherwise current owner immediately when its last reference is lost."
  (when (and (= generation (hermes-dashboard-transport-client-generation client))
             (= attempt (hermes-dashboard-transport-client-reconnect-attempts client))
             (hermes-dashboard-transport--current-registry-owner-p client)
             (not (hermes-dashboard-transport-client-stopping-p client)))
    (if (> (hermes-dashboard-transport-client-refcount client) 0)
        t
      (hermes-dashboard-transport--finalize-reconnect
       client "Hermes dashboard reconnect abandoned")
      nil)))

(defun hermes-dashboard-transport--take-reconnect (client message retry)
  "Reserve CLIENT's replacement before effects for MESSAGE.
RETRY preserves the current campaign's readiness and unsent requests.
Return captured resources, never a lease on later client state."
  (let ((snapshot (hermes-dashboard-transport--stop-snapshot client message nil)))
    (if retry
        (progn
          (when (hermes-dashboard-transport-client-reconnecting-p client)
            (cl-incf (hermes-dashboard-transport-client-reconnect-attempts client)))
          (setq snapshot (plist-put snapshot :requests nil)
                snapshot (plist-put snapshot :retirement-fns nil)
                snapshot (plist-put snapshot :ready nil)
                snapshot (plist-put snapshot :events nil)))
      (cl-incf (hermes-dashboard-transport-client-generation client))
      (hermes-dashboard-transport--clear-table
       (hermes-dashboard-transport-client-pending client))
      (hermes-dashboard-transport--reset-readiness client))
    (clrhash (hermes-dashboard-transport-client-server-requests client))
    (setf (hermes-dashboard-transport-client-server-requests-capability client) nil
          (hermes-dashboard-transport-client-declines-not-shown-p client) nil)
    (setf (hermes-dashboard-transport-client-websocket client) nil
          (hermes-dashboard-transport-client-startup-cancel client) nil
          (hermes-dashboard-transport-client-idle-timer client) nil
          (hermes-dashboard-transport-client-heartbeat-timer client) nil
          (hermes-dashboard-transport-client-ready-p client) nil
          (hermes-dashboard-transport-client-reconnecting-p client) t
          (hermes-dashboard-transport-client-stopping-p client) nil)
    snapshot))

(defun hermes-dashboard-transport--reconnect-effects (snapshot manual current)
  "Retire SNAPSHOT resources; close its socket only for MANUAL.
Check CURRENT after each effect for reference-only abandonment."
  (cl-flet ((retire (function &rest args)
              (apply #'hermes-dashboard-transport--attempt function args)
              (funcall current)))
    (mapc #'retire (plist-get snapshot :retirement-fns))
    (when (functionp (plist-get snapshot :startup))
      (retire (plist-get snapshot :startup)))
    (dolist (timer (append (list (plist-get snapshot :idle)
                                (plist-get snapshot :heartbeat))
                          (mapcar (lambda (request) (plist-get request :timer))
                                  (plist-get snapshot :requests))))
      (when timer (retire #'cancel-timer timer)))
    (when (and manual (plist-get snapshot :websocket) (fboundp 'websocket-close))
      (retire
       #'websocket-close (plist-get snapshot :websocket)))
    (dolist (request (plist-get snapshot :requests))
      (when (functionp (plist-get request :reject))
        (retire
         (plist-get request :reject) (plist-get snapshot :message))))
    (dolist (event (plist-get snapshot :events))
      (dolist (fn (plist-get snapshot :event-fns))
        (retire fn event)))
    (when (plist-get snapshot :ready)
      (retire
       #'hermes--promise-reject (plist-get snapshot :ready)
       (plist-get snapshot :message)))))

(defun hermes-dashboard-transport--begin-reconnect (client message manual retry maximum)
  "Reserve CLIENT's reconnect for MESSAGE, then retire captured work.
MANUAL resets the budget and starts immediately; RETRY retains readiness.
MAXIMUM bounds attempts."
  (when manual
    (setf (hermes-dashboard-transport-client-reconnect-attempts client) 0))
  (let* ((snapshot (hermes-dashboard-transport--take-reconnect client message retry))
         (generation (hermes-dashboard-transport-client-generation client))
         (attempt (hermes-dashboard-transport-client-reconnect-attempts client))
         (current (lambda () (hermes-dashboard-transport--reconnect-current-p
                              client generation attempt))))
    (hermes-dashboard-transport--reconnect-effects snapshot manual current)
    (unless retry
      (dolist (fn (plist-get snapshot :event-fns))
        (when (funcall current)
          (hermes-dashboard-transport--attempt
           fn (list :type 'status :status (if manual "reconnecting" "closed")
                    :content (plist-get snapshot :message)))))
      (when (funcall current)
        (hermes-dashboard-transport--arm-ready-timeout client)))
    (when (funcall current)
      (if manual
          (hermes-dashboard-transport--reconnect-attempt client attempt generation maximum t)
        (hermes-dashboard-transport--schedule-reconnect client attempt generation maximum)))))

(defun hermes-dashboard-transport-reconnect (client &optional message)
  "Restart CLIENT's dashboard WebSocket in place.
Preserve attached subscribers and registry ownership, rejecting old requests.
Reset the reconnect budget and try immediately, even with auto-retry disabled.
MESSAGE describes the restart in local status UI and reject callbacks."
  (unless (hermes-dashboard-transport-client-p client)
    (user-error "No Hermes dashboard transport client to reconnect"))
  (unless (> (or (hermes-dashboard-transport-client-refcount client) 0) 0)
    (user-error "No attached Hermes chat buffers to reconnect"))
  (when (hermes-dashboard-transport--current-registry-owner-p client)
    (hermes-dashboard-transport--begin-reconnect
     client (or message "Hermes dashboard socket reconnecting") t nil
     (if (hermes-dashboard-transport--reconnect-enabled-p)
         hermes-dashboard-transport-reconnect-max-attempts 1)))
  client)

(defun hermes-dashboard-transport--reconnect-enabled-p ()
  "Return non-nil when proactive shared-socket reconnect is configured."
  (and (numberp hermes-dashboard-transport-reconnect-max-attempts)
       (> hermes-dashboard-transport-reconnect-max-attempts 0)))

(defun hermes-dashboard-transport--should-reconnect-p (client)
  "Return non-nil when CLIENT should reconnect after an unexpected close.
Reconnect only while at least one buffer is attached and reconnect is enabled."
  (and (hermes-dashboard-transport--reconnect-enabled-p)
       (> (or (hermes-dashboard-transport-client-refcount client) 0) 0)))

(defun hermes-dashboard-transport--reconnect-backoff (attempt)
  "Return the backoff delay in seconds for reconnect ATTEMPT, 0-based."
  (min hermes-dashboard-transport-reconnect-max-delay
       (* hermes-dashboard-transport-reconnect-base-delay
          (expt 2 attempt))))

(defun hermes-dashboard-transport--schedule-reconnect
    (client attempt &optional generation maximum)
  "Schedule CLIENT's ATTEMPT once under captured GENERATION and MAXIMUM."
  (let ((generation (or generation (hermes-dashboard-transport-client-generation client)))
        (maximum (or maximum hermes-dashboard-transport-reconnect-max-attempts))
        fired)
    (when (hermes-dashboard-transport--reconnect-current-p client generation attempt)
      (prog1
          (hermes-dashboard-transport--schedule
           (hermes-dashboard-transport--reconnect-backoff attempt)
           (lambda ()
             (unless fired
               (setq fired t)
               (when (hermes-dashboard-transport--reconnect-current-p client generation attempt)
                 (hermes-dashboard-transport--reconnect-attempt
                  client attempt generation maximum)))))
        (hermes-dashboard-transport--reconnect-current-p client generation attempt)))))

(defun hermes-dashboard-transport--reconnect-attempt
    (client attempt &optional generation maximum interactive)
  "Authenticate and dial CLIENT for ATTEMPT under GENERATION and MAXIMUM.
INTERACTIVE permits login only for the first manual attempt.
Opening does not settle readiness or schedule another attempt."
  (let* ((generation (or generation (hermes-dashboard-transport-client-generation client)))
         (maximum (or maximum hermes-dashboard-transport-reconnect-max-attempts))
         (endpoint (copy-sequence (hermes-dashboard-transport-client-base-url client)))
         (current (lambda ()
                    (and (equal endpoint (hermes-dashboard-transport-client-base-url client))
                         (hermes-dashboard-transport--reconnect-current-p
                          client generation attempt))))
         settled)
    (when (and (funcall current)
               (hermes-dashboard-transport-client-reconnecting-p client))
      (if (or (not maximum) (>= attempt maximum))
          (hermes-dashboard-transport--finalize-reconnect
           client "Hermes dashboard reconnect failed")
        (cl-labels
            ((fail (_reason)
               (unless settled
                 (setq settled t)
                 (when (funcall current)
                   (setf (hermes-dashboard-transport-client-reconnect-attempts client) (1+ attempt))
                   (hermes-dashboard-transport--schedule-reconnect
                    client (1+ attempt) generation maximum))))
             (open (auth)
               (unless settled
                 (when (funcall current)
                   (condition-case err
                       (progn
                         (when auth (hermes-dashboard-transport--install-auth client auth))
                         (when-let* ((socket (hermes-dashboard-transport--open-owned-websocket
                                              client (hermes-dashboard-transport--client-websocket-url client)
                                              generation)))
                           (if (funcall current)
                               (setf (hermes-dashboard-transport-client-websocket client) socket)
                             (when (fboundp 'websocket-close)
                               (hermes-dashboard-transport--attempt #'websocket-close socket))))
                         (setq settled t))
                     (error (fail err)))))))
          (condition-case err
              (if (and (hermes-dashboard-transport-client-base-url client)
                       (not (hermes-dashboard-transport-client-credential-reusable-p client)))
                  (hermes--promise-catch
                   (hermes--promise-then
                    (hermes-dashboard-transport--remote-auth-async
                     (hermes-dashboard-transport-client-host client)
                     (hermes-dashboard-transport-client-port client)
                     (hermes-dashboard-transport-client-base-url client)
                     (or (hermes-dashboard-transport-client-auth-method client) 'auto)
                     (hermes-dashboard-transport-client-auth-token client)
                     (and interactive (= attempt 0))
                     (lambda (expected next)
                       (hermes-dashboard-transport--startup-cancel-setter
                        client expected next (lambda () (and (not settled) (funcall current)))))
                     (lambda () (and (not settled) (funcall current))))
                    #'open)
                   #'fail)
                (open nil))
            (error (fail err))))))))

(defun hermes-dashboard-transport--finalize-reconnect (client message)
  "Report terminal reconnect MESSAGE and stop CLIENT."
  (hermes-dashboard-transport-stop
   client message (list :type 'status :status "closed" :content message)))

(defun hermes-dashboard-transport--current-registry-owner-p (client)
  "Return non-nil when CLIENT still owns its endpoint registry entry."
  (let ((key (hermes-dashboard-transport-client-endpoint-key client)))
    (or (null key)
        (eq (gethash key hermes-dashboard-transport--clients) client))))

(defun hermes-dashboard-transport--handle-socket-down (client message &optional websocket)
  "React to CLIENT's current WEBSOCKET loss with MESSAGE.
Reserve recovery before callbacks; pre-ready retries preserve unsent work."
  (when (and (or (null websocket)
                 (hermes-dashboard-transport--current-websocket-p client websocket))
             (not (hermes-dashboard-transport-client-stopping-p client))
             (hermes-dashboard-transport--current-registry-owner-p client))
    (if (not (hermes-dashboard-transport--should-reconnect-p client))
        (hermes-dashboard-transport-stop
         client message (list :type 'status :status "closed" :content message))
      (hermes-dashboard-transport--begin-reconnect
       client message nil
       ;; The first handshake is also a readiness campaign.  A socket that
       ;; closes before gateway.ready must not reject its existing waiters.
       (and (not (hermes-dashboard-transport-client-ready-p client))
            (or (hermes-dashboard-transport-client-reconnecting-p client)
                (when-let* ((ready (hermes-dashboard-transport-client-ready-promise client)))
                  (eq (hermes--promise-state ready) 'pending))))
       hermes-dashboard-transport-reconnect-max-attempts))))

(defun hermes-dashboard-transport--default-websocket-open (url client)
  "Open URL for CLIENT using websocket.el."
  (hermes-dashboard-transport--require-websocket)
  (let ((redacted-url
         (hermes-dashboard-transport--client-redacted-websocket-url client)))
    (hermes-dashboard-transport--call-with-redacted-websocket-state
     url redacted-url
     (lambda ()
       (websocket-open
        url
        :on-message (lambda (websocket frame)
                      (when (hermes-dashboard-transport--current-websocket-p
                             client websocket)
                        (hermes-dashboard-transport--handle-frame
                         client (websocket-frame-text frame))))
        :on-error (lambda (websocket _type error)
                    (hermes-dashboard-transport--handle-socket-down
                     client
                     (format "Hermes dashboard WebSocket error: %s"
                             (hermes-dashboard-transport--redact-secret
                              (format "%s" error)
                              (hermes-dashboard-transport--client-secrets
                               client)))
                     websocket))
        :on-close (lambda (websocket)
                    (hermes-dashboard-transport--handle-socket-down
                     client "Hermes dashboard WebSocket closed" websocket)))))))

(cl-defun hermes-dashboard-transport-open-websocket
    (url redacted-url secrets &key on-message on-close on-error)
  "Open a raw dashboard WebSocket to URL with credential redaction.
REDACTED-URL hides the credential in the process name and the websocket's stored
URL; SECRETS are scrubbed from any error text.  ON-MESSAGE is called with each
frame's text, ON-CLOSE with no arguments, and ON-ERROR with a redacted message.
Return the websocket object.  This is the generic counterpart to the chat
client's own connect path, for callers (e.g. the kanban events tail) that own a
separate socket carrying plain JSON frames."
  (hermes-dashboard-transport--require-websocket)
  (hermes-dashboard-transport--call-with-redacted-websocket-state
   url redacted-url
   (lambda ()
     (websocket-open
      url
      :on-message (lambda (_ws frame)
                    (when on-message
                      (funcall on-message (websocket-frame-text frame))))
      :on-error (lambda (_ws _type err)
                  (when on-error
                    (funcall on-error
                             (hermes-dashboard-transport--redact-secret
                              (format "%s" err) secrets))))
      :on-close (lambda (_ws)
                  (when on-close (funcall on-close)))))))

(defun hermes-dashboard-transport--default-websocket-send (websocket text)
  "Send TEXT on WEBSOCKET using websocket.el."
  (hermes-dashboard-transport--require-websocket)
  (websocket-send-text websocket text))

(defvar hermes-dashboard-transport-make-process-function
  #'hermes-dashboard-transport--default-make-process
  "Function used to start the dashboard process.
It is called with a `make-process'-like plist plus private key :env.")

(defvar hermes-dashboard-transport-websocket-open-function
  #'hermes-dashboard-transport--default-websocket-open
  "Function used to open the dashboard WebSocket.
It is called with the tokenized URL and the dashboard client.")

(defvar hermes-dashboard-transport-websocket-send-function
  #'hermes-dashboard-transport--default-websocket-send
  "Function used to send an encoded JSON-RPC frame over WebSocket.")

;;; JSON-RPC plumbing

(defun hermes-dashboard-transport--encode-frame (frame)
  "Encode JSON-RPC FRAME as a JSON string."
  (json-serialize frame))

(defun hermes-dashboard-transport--decode-frame (text)
  "Decode JSON-RPC TEXT, retaining exact JSON types for task snapshots."
  (if (stringp text)
      (let* ((frame (hermes-transport-json-parse text))
             (params (hermes-transport--get frame 'params))
             (type (hermes-transport--get params 'type))
             (payload (hermes-transport--get params 'payload)))
        ;; An explicit empty list clears the panel; null or false must not.
        (if (and (equal (hermes-transport--get frame 'method) "event")
                 (or (equal type "todo.updated")
                     (and (equal type "tool.complete")
                          (member (hermes-transport--get payload 'name)
                                  '("todo_list" "todo")))))
            (hermes-transport-json-parse-lossless text)
          (when-let* ((result (hermes-transport--get frame 'result))
                      ((hermes-transport--field-present-p result 'todo_state)))
            ;; Preserve just this snapshot's JSON types; ordinary RPC callers
            ;; still receive the established alist/list result representation.
            (setf (alist-get 'todo_state result)
                  (hermes-transport--get
                   (hermes-transport--get
                    (hermes-transport-json-parse-lossless text) 'result) 'todo_state)))
          frame))
    text))

(defun hermes-dashboard-transport--jsonrpc-request (id method params)
  "Return a JSON-RPC request frame for ID, METHOD, and PARAMS."
  `((jsonrpc . "2.0")
    (id . ,id)
    (method . ,method)
    (params . ,(or params '()))))

(defun hermes-dashboard-transport--next-id (client)
  "Return CLIENT's next monotonically distinct JSON-RPC id."
  (let ((next (1+ (or (hermes-dashboard-transport-client-next-id client) 0))))
    (setf (hermes-dashboard-transport-client-next-id client) next)
    (format "hermes-el-%d" next)))

(defun hermes-dashboard-transport--ensure-pending (client)
  "Return CLIENT's pending request table, creating it if needed."
  (or (hermes-dashboard-transport-client-pending client)
      (setf (hermes-dashboard-transport-client-pending client)
            (make-hash-table :test #'equal))))

(defun hermes-dashboard-transport--send-failure-message
    (client method condition)
  "Return redacted send failure text for CLIENT, METHOD, and CONDITION."
  (hermes-dashboard-transport--normalized-error-message
   client
   (format "Hermes dashboard request %s failed before send: %s"
           method (error-message-string condition))))

(defun hermes-dashboard-transport--cancel-request-timer (request)
  "Cancel the timeout timer stored in pending REQUEST, if any."
  (when-let* ((timer (plist-get request :timer)))
    (cancel-timer timer)))

(defun hermes-dashboard-transport--take-pending (client id)
  "Remove and return CLIENT's pending request ID, cancelling its timer."
  (and-let* ((pending (hermes-dashboard-transport-client-pending client))
             (request (gethash id pending)))
    (remhash id pending)
    (hermes-dashboard-transport--cancel-request-timer request)
    request))

(defun hermes-dashboard-transport-cancel-owner-requests (client owner)
  "Silently cancel pending CLIENT requests belonging to OWNER.
Return the number cancelled.  This releases callbacks and timeout timers
without reporting teardown as a request failure."
  (let (ids)
    (when-let* (((hermes-dashboard-transport-client-p client))
                (pending (hermes-dashboard-transport-client-pending client)))
      (maphash (lambda (id request)
                 (when (eq owner (plist-get request :owner))
                   (push id ids)))
               pending))
    (mapc (lambda (id)
            (hermes-dashboard-transport--take-pending client id))
          ids)
    (length ids)))

(defun hermes-dashboard-transport--on-request-timeout (client id)
  "Reject CLIENT's pending request ID after its timeout elapses."
  (when-let* ((request (hermes-dashboard-transport--take-pending client id)))
    (hermes-dashboard-transport--reject-pending-request
     client request
     (hermes-dashboard-transport--normalized-error-message
      client
      (format "Hermes dashboard request %s timed out"
              (plist-get request :method))))))

(defun hermes-dashboard-transport--request-timeout (method)
  "Return the request timeout for METHOD, or nil when disabled."
  (and hermes-dashboard-transport-request-timeout
       (if (member method '("prompt.submit" "session.compress"))
           (max 1800 hermes-dashboard-transport-request-timeout)
         hermes-dashboard-transport-request-timeout)))

(defun hermes-dashboard-transport--arm-request-timer (client id method)
  "Return a timeout timer for CLIENT's request ID and METHOD."
  (and-let* ((timeout (hermes-dashboard-transport--request-timeout method)))
    (run-at-time timeout nil
                 #'hermes-dashboard-transport--on-request-timeout
                 client id)))

(defun hermes-dashboard-transport--when-ready (client on-ready on-fail)
  "Run ON-READY once CLIENT can send, or ON-FAIL with the failure reason.
Sends immediately when CLIENT is already ready or carries no readiness promise
\(as in tests); otherwise defers until the readiness promise settles."
  (let ((promise (hermes-dashboard-transport-client-ready-promise client)))
    (if (or (hermes-dashboard-transport-client-ready-p client)
            (not (hermes--promise-p promise)))
        (funcall on-ready)
      (hermes--promise-subscribe
       promise
       (lambda (_value) (funcall on-ready))
       (lambda (reason) (funcall on-fail reason))))))

(defun hermes-dashboard-transport-when-ready (client on-ready on-fail)
  "Call ON-READY without arguments when CLIENT can send.
Call ON-FAIL with the failure reason if CLIENT's readiness promise rejects.
If CLIENT is ready or has no readiness promise, call ON-READY immediately;
otherwise subscribe to its current readiness promise.  Callbacks run in the
settling caller's context, without a buffer guarantee.  Callers must retain
their own operation guards across the wait.  The return value is unspecified."
  (hermes-dashboard-transport--when-ready client on-ready on-fail))

(defun hermes-dashboard-transport--send-frame (client id method frame reject)
  "Send FRAME for pending request ID/METHOD on CLIENT.
Reject the pending request through REJECT when the WebSocket send fails."
  (condition-case err
      (funcall hermes-dashboard-transport-websocket-send-function
               (hermes-dashboard-transport-client-websocket client)
               (hermes-dashboard-transport--encode-frame frame))
    (error
     (hermes-dashboard-transport--take-pending client id)
     (hermes-dashboard-transport--reject-pending-request
      client (list :method method :reject reject)
      (hermes-dashboard-transport--send-failure-message client method err)))))

(defvar hermes-dashboard-transport-dispatch-guard nil
  "Optional predicate captured by RPCs and checked immediately before sending.
A retired request is rejected and its pending timer is cancelled.")

(defvar hermes-dashboard-transport-request-structured-error nil
  "Non-nil means retain JSON-RPC code/data for this request's rejection.
Transport failures remain strings; ordinary callers retain string rejections.")

(defun hermes-dashboard-transport-request (client method &optional params resolve reject)
  "Send METHOD with PARAMS for CLIENT and correlate response callbacks.
RESOLVE is called with the JSON-RPC result.  REJECT is called with the error
message when provided.  Server errors retain numeric `hermes-rpc-code' and
`hermes-rpc-method' text properties for routing decisions; local failures have
neither.  The frame is deferred until CLIENT becomes ready, so
callers never wait on the connection handshake themselves.  Return the request
id."
  (let* ((guard hermes-dashboard-transport-dispatch-guard)
         (id (hermes-dashboard-transport--next-id client))
         (pending (hermes-dashboard-transport--ensure-pending client))
         (frame (hermes-dashboard-transport--jsonrpc-request id method params))
         (timer (hermes-dashboard-transport--arm-request-timer client id method)))
    (puthash id (list :method method :resolve resolve :reject reject :timer timer
                      :structured-error hermes-dashboard-transport-request-structured-error
                      :owner hermes-dashboard-transport-request-owner
                      :lossless-result
                      (and hermes-dashboard-transport-request-lossless-result
                           (member method '("delegation.status" "subagent.list" "process.list"
                                            "profiles.list" "session.list"
                                            "session.create" "session.title"
                                            "session.active_list" "agents.list"))))
             pending)
    (hermes-dashboard-transport--when-ready
     client
     (lambda ()
       (when (gethash id pending)
         (if (and guard (not (funcall guard)))
             (hermes-dashboard-transport--reject-pending-request
              client (hermes-dashboard-transport--take-pending client id)
              "Retired browser operation")
           (hermes-dashboard-transport--send-frame client id method frame reject))))
     (lambda (reason)
       (when (hermes-dashboard-transport--take-pending client id)
         (hermes-dashboard-transport--reject-pending-request
          client (list :method method :reject reject)
          (hermes-dashboard-transport--normalized-error-message client reason)))))
    id))

(defun hermes-dashboard-transport-call (client method &optional params)
  "Send METHOD with PARAMS for CLIENT and return a promise of its response.
The promise resolves with the JSON-RPC result and rejects with the error
message, adapting `hermes-dashboard-transport-request' callbacks so callers can
compose with `hermes--promise-then' instead of nesting RESOLVE/REJECT.

This is the low-level promise primitive for a raw method/params call; callers
with a typed wrapper (`hermes-dashboard-transport-session-*' and friends) use
`hermes-dashboard-transport-call-fn' to reuse the wrapper's parameter building."
  (let ((promise (hermes--promise-make)))
    (hermes-dashboard-transport-request
     client method params
     (lambda (result) (hermes--promise-resolve promise result))
     (lambda (reason) (hermes--promise-reject promise reason)))
    promise))

(defun hermes-dashboard-transport-call-fn (fn &rest args)
  "Call RPC wrapper FN with ARGS and return a promise of its result.
FN must accept trailing :resolve/:reject keywords, as the typed
`hermes-dashboard-transport-*' wrappers do, letting callers compose with
`hermes--promise-then' instead of nesting RESOLVE/REJECT."
  (let ((promise (hermes--promise-make)))
    (apply fn (append args
                      (list :resolve
                            (lambda (result)
                              (hermes--promise-resolve promise result))
                            :reject
                            (lambda (message)
                              (hermes--promise-reject promise message)))))
    promise))

;;; Server-originated requests

(defun hermes-dashboard-transport-server-request-current-p (request)
  "Return non-nil while REQUEST owns its connection and session recipient."
  (let ((client (plist-get request :client)))
    (and (plist-get request :active)
         (hermes-dashboard-transport-client-p client)
         (not (hermes-dashboard-transport-client-stopping-p client))
         (eq (plist-get request :socket)
             (hermes-dashboard-transport-client-websocket client))
         (eql (plist-get request :generation)
              (hermes-dashboard-transport-client-generation client))
         (eq request (gethash (plist-get request :id)
                             (hermes-dashboard-transport-client-server-requests client)))
         (eq (plist-get request :subscriber)
             (gethash (plist-get request :session-id)
                      (hermes-dashboard-transport-client-session-index client))))))

(defconst hermes-dashboard-transport--window-requests
  '("preview.read" "preview.act" "terminal.read" "window.read" "tour")
  "Server requests that only the window showing their session answers.")

(defconst hermes-dashboard-transport--not-shown-code 4404
  "JSON-RPC error code declining a window request no window here shows.
The backend keeps the request open for other clients until all decline.")

(defun hermes-dashboard-transport-answer-request
    (request result &optional resolve reject error-code)
  "Answer server REQUEST once with RESULT on its originating socket.
RESOLVE receives a local send receipt, not backend acceptance.  REJECT receives
a fixed safe diagnostic.  ERROR-CODE sends a refusal instead of RESULT.
Secret values are never placed in the outgoing RPC correlation table."
  (if (not (hermes-dashboard-transport-server-request-current-p request))
      (when reject (funcall reject "Hermes request no longer pending"))
    ;; Retire before sending: a partial write is uncertain, never retry it.
    (setf (plist-get request :active) nil)
    (let ((sent
           (condition-case nil
               (progn
                 (funcall hermes-dashboard-transport-websocket-send-function
                          (plist-get request :socket)
                          (hermes-dashboard-transport--encode-frame
                           `((jsonrpc . "2.0") (id . ,(plist-get request :id))
                             ,(if error-code
                                  `(error . ((code . ,error-code)
                                             (message . ,(if (eql error-code hermes-dashboard-transport--not-shown-code)
                                                             "No window in this client shows the session"
                                                           "Request unsupported by this client"))))
                                `(result . ,result)))))
                 t)
             ((error quit) nil))))
      (if sent
          (when resolve (funcall resolve '((status . "sent"))))
        (when reject (funcall reject "Hermes response send failed; delivery uncertain"))))))

(defun hermes-dashboard-transport--server-request-event (request params)
  "Return a native prompt event for REQUEST with safe PARAMS fields."
  (let* ((method (plist-get request :method))
         (event (hermes-dashboard-transport--prompt-request-event
                 (concat method ".request")
                 `((session_id . ,(plist-get request :session-id))) params)))
    (append (list :server-request request :server-request-required-p t)
            (plist-put event :request-id (format "server:%S" (plist-get request :id))))))

(defun hermes-dashboard-transport--handle-server-request (client frame)
  "Admit server FRAME only to CLIENT's exact session owner, or refuse it."
  (let* ((id (hermes-transport--get frame 'id))
         (method (hermes-transport--get frame 'method))
         (params (hermes-transport--get frame 'params))
         (sid (hermes-transport--get params 'session_id))
         (subscriber (gethash sid (hermes-dashboard-transport-client-session-index client)))
         (table (hermes-dashboard-transport-client-server-requests client))
         (previous (gethash id table)))
    ;; A replay can contain locks accepted by another surface.  Reuse the
    ;; exact handle; admission deduplication must not discard those answers.
    (when (and previous
               (hermes-dashboard-transport-server-request-current-p previous)
               (equal method "clarify")
               (equal method (plist-get previous :method))
               (equal sid (plist-get previous :session-id))
               (hermes-transport--field-present-p params 'answers))
      (hermes-dashboard-transport--dispatch-event
       client (hermes-dashboard-transport--server-request-event previous params)))
    (when (and (or (stringp id) (integerp id))
               (hermes-dashboard-transport-client-websocket client)
               (not (hermes-dashboard-transport-client-stopping-p client))
               (or subscriber (null sid) (equal sid ""))
               (or (not previous)
                   (and (plist-get previous :active)
                        (not (hermes-dashboard-transport-server-request-current-p previous)))))
      (let* ((request (list :id id :method method :session-id sid :subscriber subscriber
                            :client client :socket (hermes-dashboard-transport-client-websocket client)
                            :generation (hermes-dashboard-transport-client-generation client)
                            :active t))
             (supported (and subscriber
                             (member method '("clarify" "approval" "sudo" "secret"
                                              "vault.unlock_prompt"
                                              "vault.save_login" "vault.code")))))
        (puthash id request table)
        (if supported
            (hermes-dashboard-transport--dispatch-event
             client (hermes-dashboard-transport--server-request-event request params))
          ;; Notify the owner first so headless completion is barred even if a
          ;; terminal event arrives while the refusal is being sent.
          (when subscriber
            (hermes-dashboard-transport--dispatch-event
             client (list :type 'status :event "request.unsupported"
                          :session-id sid :server-request request
                          :server-request-required-p t
                          :content "Unsupported backend request declined")))
          (hermes-dashboard-transport-answer-request
           request nil nil nil
           (if (and (hermes-dashboard-transport-client-declines-not-shown-p client)
                    (member method hermes-dashboard-transport--window-requests))
               hermes-dashboard-transport--not-shown-code
             -32601)))))))

(defun hermes-dashboard-transport--cancel-server-request (client params)
  "Retire only the request named by CLIENT's cancellation PARAMS."
  (let* ((payload (hermes-transport--get params 'payload))
         (request (gethash (hermes-transport--get payload 'id)
                           (hermes-dashboard-transport-client-server-requests client))))
    (when (and (hermes-dashboard-transport-server-request-current-p request)
               (equal (plist-get request :method) (hermes-transport--get payload 'method))
               (equal (plist-get request :session-id) (hermes-transport--get params 'session_id)))
      (setf (plist-get request :active) nil)
      (hermes-dashboard-transport--dispatch-event
       client (list :type 'status :event "request.cancel" :prompt-expire-p t
                    :prompt-type (plist-get request :method)
                    :request-id (format "server:%S" (plist-get request :id))
                    :session-id (plist-get request :session-id)
                    :content "Backend request no longer pending")))))

(defun hermes-dashboard-transport--negotiate-server-requests (client current)
  "Advertise CLIENT's dispatcher once while CURRENT owns this connection."
  (unless (hermes-dashboard-transport-client-server-requests-capability client)
    (setf (hermes-dashboard-transport-client-server-requests-capability client) 'pending)
    (hermes-dashboard-transport-request
     client "client.capabilities" '((server_requests . t))
     (lambda (result)
       (when (funcall current)
         (setf (hermes-dashboard-transport-client-server-requests-capability client) t
               (hermes-dashboard-transport-client-declines-not-shown-p client)
               (eq (hermes-transport--get result 'declines_not_shown) t))))
     (lambda (message)
       (when (funcall current)
         (setf (hermes-dashboard-transport-client-server-requests-capability client) 'unavailable)
         (hermes-dashboard-transport--dispatch-event
          client (list :type 'status :event "client.capabilities"
                       :content (if (and (stringp message) (> (length message) 0)
                                         (eql (get-text-property 0 'hermes-rpc-code message) -32601))
                                    "Gateway lacks server-request negotiation; legacy events only"
                                  "Server-request negotiation failed; interaction support unavailable"))))))))

;;; Connection startup and readiness

(defvar hermes-dashboard-transport-process-live-p-function
  (lambda (process)
    (or (not (processp process)) (process-live-p process)))
  "Function returning non-nil while a dashboard process is live.")

(defun hermes-dashboard-transport--process-live-p (process)
  "Return non-nil while PROCESS is live."
  (funcall hermes-dashboard-transport-process-live-p-function process))

(defun hermes-dashboard-transport--process-exit-detail (process)
  "Return a safe actionable bind failure detail from PROCESS output."
  (when-let* ((buffer (ignore-errors (process-buffer process)))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (let ((case-fold-search t)
            (tail (buffer-substring-no-properties
                   (max (point-min) (- (point-max) 2048)) (point-max))))
        (when (string-match "address already in use" tail)
          (match-string 0 tail))))))

(defun hermes-dashboard-transport--process-exit-message (client process)
  "Return a redacted terminal exit message for CLIENT's PROCESS."
  (let ((detail (hermes-dashboard-transport--process-exit-detail process)))
    (hermes-dashboard-transport--normalized-error-message
     client
     (concat "Hermes dashboard process exited at "
             (format "%s:%s" (hermes-dashboard-transport-client-host client)
                     (hermes-dashboard-transport-client-port client))
             (if detail (concat ": " detail) "; see  *hermes-dashboard*")))))

(defun hermes-dashboard-transport--handle-process-exit
    (client process process-generation)
  "Retire CLIENT when PROCESS exits in its owning PROCESS-GENERATION."
  (when (and (= process-generation
                (hermes-dashboard-transport-client-process-generation client))
             (eq process (hermes-dashboard-transport-client-process client))
             (not (hermes-dashboard-transport--process-live-p process)))
    (let ((message (hermes-dashboard-transport--process-exit-message client process)))
      (hermes-dashboard-transport-stop
       client message (list :type 'error :event "jsonrpc.error") t))))

(defun hermes-dashboard-transport--start-process (client command env)
  "Start CLIENT's dashboard process using COMMAND and ENV."
  (let* ((process-generation
          (cl-incf (hermes-dashboard-transport-client-process-generation client)))
         (process
          (funcall hermes-dashboard-transport-make-process-function
                   :name "hermes-dashboard"
                   :buffer " *hermes-dashboard*"
                   :command command
                   :env env
                   :connection-type 'pipe
                   :noquery t
                   :sentinel
                   (lambda (process _event)
                     (hermes-dashboard-transport--handle-process-exit
                      client process process-generation)))))
    (when (processp process)
      (process-put process 'warm-restart
                   #'hermes-dashboard-transport--warm-restart-entry))
    process))

(defun hermes-dashboard-transport--connection-error (client)
  "Return a redacted connection failure message for CLIENT."
  (format "Hermes dashboard WebSocket did not become ready at %s"
          (hermes-dashboard-transport--client-redacted-websocket-url client)))

(defun hermes-dashboard-transport--connection-error-message
    (client &optional condition)
  "Return a redacted connection error message for CLIENT and CONDITION."
  (let ((message (hermes-dashboard-transport--connection-error client)))
    (if condition
        (format "%s (%s)"
                message
                (hermes-dashboard-transport--condition-message client condition))
      message)))

(defun hermes-dashboard-transport--open-websocket-once (client url)
  "Open CLIENT's WebSocket at URL once."
  (funcall hermes-dashboard-transport-websocket-open-function url client))

(defun hermes-dashboard-transport--open-owner-current-p
    (client generation process process-generation)
  "Return non-nil when CLIENT owns GENERATION and PROCESS.
PROCESS-GENERATION identifies the captured child lifetime."
  (and (hermes-dashboard-transport--generation-live-p client generation)
       (or (not (eq (hermes-dashboard-transport-client-credential-kind client)
                    'spawn))
           (and (= process-generation
                   (hermes-dashboard-transport-client-process-generation client))
                (eq process (hermes-dashboard-transport-client-process client))
                (hermes-dashboard-transport--process-live-p process)))))

(defun hermes-dashboard-transport--open-owned-websocket (client url generation)
  "Open URL only while CLIENT owns GENERATION and its spawned process."
  (let ((process (hermes-dashboard-transport-client-process client))
        (process-generation
         (hermes-dashboard-transport-client-process-generation client)))
    (if (not (hermes-dashboard-transport--open-owner-current-p
              client generation process process-generation))
        (progn
          (hermes-dashboard-transport--handle-process-exit
           client process process-generation)
          nil)
      (condition-case err
          (let ((websocket
                 (hermes-dashboard-transport--open-websocket-once client url)))
            (if (hermes-dashboard-transport--open-owner-current-p
                 client generation process process-generation)
                websocket
              (when (fboundp 'websocket-close)
                (hermes-dashboard-transport--attempt #'websocket-close websocket))
              (hermes-dashboard-transport--handle-process-exit
               client process process-generation)
              nil))
        (error
         (hermes-dashboard-transport--handle-process-exit
          client process process-generation)
         (signal (car err) (cdr err)))))))

(defvar hermes-dashboard-transport-schedule-function
  (lambda (delay fn &rest args) (apply #'run-at-time delay nil fn args))
  "Function used to schedule deferred dashboard connection work.
Called with DELAY seconds, a FUNCTION, and its ARGS.  Tests rebind it to drive
the timer-based connect and readiness flow without real timers.")

(defun hermes-dashboard-transport--schedule (delay fn &rest args)
  "Schedule FN with ARGS after DELAY seconds via the schedule function."
  (apply hermes-dashboard-transport-schedule-function delay fn args))

(defun hermes-dashboard-transport--fail-ready (client message)
  "Report MESSAGE for CLIENT, reject its readiness, and release its resources.
Used when the connection or `gateway.ready' handshake fails asynchronously."
  (let ((message
         (if (and (hermes-dashboard-transport-client-auth-method client)
                  (hermes-dashboard-transport--loopback-host-p
                   (hermes-dashboard-transport-client-host client)))
             (concat message
                     "; this dashboard is externally managed: check its service "
                     "and reconnect (Emacs will not start it)")
           message)))
    (hermes-dashboard-transport-stop
     client message
     (list :type 'error :event "jsonrpc.error" :content message))))

(defun hermes-dashboard-transport--generation-live-p (client generation)
  "Return non-nil when GENERATION still owns CLIENT startup work."
  (and (hermes-dashboard-transport--client-viable-p client)
       (= generation (hermes-dashboard-transport-client-generation client))))

(defun hermes-dashboard-transport--connect-attempt-limit (client)
  "Return how many WebSocket connection attempts CLIENT's startup may make.
While CLIENT's spawned child process is alive, allow at least
`hermes-dashboard-transport-spawn-connect-timeout' seconds of attempts: the
child's exit, not this budget, reports a dashboard that died."
  (let ((retries (max 1 hermes-dashboard-transport-connect-retries))
        (process (hermes-dashboard-transport-client-process client)))
    (if (and (numberp hermes-dashboard-transport-spawn-connect-timeout)
             (eq (hermes-dashboard-transport-client-credential-kind client) 'spawn)
             (processp process)
             (hermes-dashboard-transport--process-live-p process))
        (max retries
             (ceiling hermes-dashboard-transport-spawn-connect-timeout
                      (max 0.01 hermes-dashboard-transport-connect-retry-delay)))
      retries)))

(defun hermes-dashboard-transport--connect-async
    (client &optional attempt generation)
  "Open CLIENT's WebSocket, retrying dashboard cold-start races asynchronously.
ATTEMPT counts retries and GENERATION identifies their startup lifetime.  This
never blocks: a transient failure reschedules the next attempt with
`hermes-dashboard-transport--schedule', a `user-error' fails fast, and
exhausting the retries fails CLIENT's readiness.  Success leaves the gateway
readiness flow to resolve the readiness promise."
  (let ((attempt (or attempt 0))
        (generation (or generation
                        (hermes-dashboard-transport-client-generation client)))
        (url (hermes-dashboard-transport--client-websocket-url client))
        (max-attempts (hermes-dashboard-transport--connect-attempt-limit client)))
    (when (hermes-dashboard-transport--generation-live-p client generation)
      (condition-case err
          (let ((websocket
                 (hermes-dashboard-transport--open-owned-websocket
                  client url generation)))
            (if (and websocket
                     (hermes-dashboard-transport--generation-live-p
                      client generation))
                (progn
                  (setf (hermes-dashboard-transport-client-websocket client)
                        websocket)
                  ;; The `gateway.ready' window starts once the socket is
                  ;; open, so a slow cold start cannot use it up first.
                  (hermes-dashboard-transport--arm-ready-timeout client))
              (when (and websocket (fboundp 'websocket-close))
                (hermes-dashboard-transport--attempt
                 #'websocket-close websocket))))
        (user-error
         (when (hermes-dashboard-transport--generation-live-p client generation)
           (hermes-dashboard-transport--fail-ready
            client (hermes-dashboard-transport--condition-message client err))))
        (error
         (when (hermes-dashboard-transport--generation-live-p client generation)
           (if (< (1+ attempt) max-attempts)
               (hermes-dashboard-transport--schedule
                hermes-dashboard-transport-connect-retry-delay
                #'hermes-dashboard-transport--connect-async
                client (1+ attempt) generation)
             (hermes-dashboard-transport--fail-ready
              client (hermes-dashboard-transport--connection-error-message
                      client err)))))))))

(defun hermes-dashboard-transport--ready-timeout-error (client)
  "Return a redacted `gateway.ready' timeout message for CLIENT."
  (format "Hermes dashboard did not become ready at %s"
          (hermes-dashboard-transport--client-redacted-websocket-url client)))

(defun hermes-dashboard-transport--arm-ready-timeout (client)
  "Fail CLIENT's readiness when `gateway.ready' does not arrive in time.
Scheduled without blocking; a no-op when CLIENT is already ready or the timeout
is disabled."
  (when hermes-dashboard-transport-ready-timeout
    (let ((generation (hermes-dashboard-transport-client-generation client)))
      (hermes-dashboard-transport--schedule
       hermes-dashboard-transport-ready-timeout
       (lambda ()
         ;; A timeout armed for an earlier connection lifetime must not tear
         ;; down a later reconnect whose own timeout window is still open.
         (when (and (= generation
                       (hermes-dashboard-transport-client-generation client))
                    (not (hermes-dashboard-transport-client-ready-p client)))
           (hermes-dashboard-transport--fail-ready
            client (hermes-dashboard-transport--ready-timeout-error client))))))))

(defun hermes-dashboard-transport--cleanup-start-failure (client)
  "Release CLIENT resources after a failed dashboard start."
  (hermes-dashboard-transport-stop
   client "Hermes dashboard transport stopped during startup"))

(cl-defun hermes-dashboard-transport--start-spawn
    (&key callback host port command token base-environment)
  "Start spawn-owned dashboard with CALLBACK and override settings.
HOST, PORT, COMMAND, TOKEN, and BASE-ENVIRONMENT override defaults."
  (let* ((host (or host "127.0.0.1"))
         (port (or port (hermes-dashboard-transport--pick-port)))
         (token (or token (hermes-dashboard-transport--generate-token)))
         (client (make-hermes-dashboard-transport-client
                  :host host :port port :token token
                  :credential-kind 'spawn :credential-reusable-p t
                  :ready-promise (hermes--promise-make)
                  :callback (or callback #'ignore)))
         (argv (hermes-dashboard-transport--command host port command))
         (env (hermes-dashboard-transport--environment token base-environment))
         (generation (hermes-dashboard-transport-client-generation client))
         (start-event (hermes-dashboard-transport--start-event host port token)))
    (hermes-dashboard-transport--dispatch-event client start-event)
    (hermes-dashboard-transport--settle-on-ready client start-event)
    (condition-case err
        (let ((process
               (hermes-dashboard-transport--start-process client argv env)))
          (if (hermes-dashboard-transport--generation-live-p client generation)
              (progn
                (setf (hermes-dashboard-transport-client-process client) process)
                (unless (hermes-dashboard-transport--process-live-p process)
                  (hermes-dashboard-transport--handle-process-exit
                   client process
                   (hermes-dashboard-transport-client-process-generation client))))
            (hermes-dashboard-transport--attempt #'delete-process process)))
      (error
       (hermes-dashboard-transport--cleanup-start-failure client)
       (signal 'user-error
               (list (hermes-dashboard-transport--condition-message
                      client err)))))
    (when (hermes-dashboard-transport--generation-live-p client generation)
      (hermes-dashboard-transport--connect-async client nil generation))
    client))

(defun hermes-dashboard-transport--install-auth (client auth)
  "Install the complete AUTH projection on CLIENT without callbacks."
  (setf (hermes-dashboard-transport-client-token client)
        (plist-get auth :token)
        (hermes-dashboard-transport-client-websocket-url client)
        (plist-get auth :url)
        (hermes-dashboard-transport-client-redacted-websocket-url client)
        (plist-get auth :redacted-url)
        (hermes-dashboard-transport-client-secrets client)
        (plist-get auth :secrets)
        (hermes-dashboard-transport-client-credential-kind client)
        (plist-get auth :kind)
        (hermes-dashboard-transport-client-credential-reusable-p client)
        (plist-get auth :reusable-p)))

(defun hermes-dashboard-transport--remote-connect (client auth)
  "Store AUTH on CLIENT, announce connecting, and open its WebSocket.
AUTH is the plist resolved by `hermes-dashboard-transport--remote-auth-async'."
  (let ((generation (hermes-dashboard-transport-client-generation client))
        (connect-event (hermes-dashboard-transport--remote-connect-event
                        (plist-get auth :redacted-url))))
    (hermes-dashboard-transport--install-auth client auth)
    (hermes-dashboard-transport--dispatch-event client connect-event)
    (hermes-dashboard-transport--settle-on-ready client connect-event)
    (when (hermes-dashboard-transport--generation-live-p client generation)
      (hermes-dashboard-transport--connect-async client nil generation))))

(cl-defun hermes-dashboard-transport--start-remote
    (&key callback host port token remote-url remote-auth-method)
  "Attach to a remote dashboard with CALLBACK and override settings.
HOST, PORT, TOKEN, REMOTE-URL, and REMOTE-AUTH-METHOD override defaults.  The
auth handshake -- the status probe and any password/ticket exchange -- resolves
asynchronously, so this returns before the WebSocket opens and never blocks
Emacs."
  (let* ((host (or host "127.0.0.1"))
         (base-url (hermes-dashboard-transport--base-url host port remote-url))
         (method (or remote-auth-method
                     hermes-dashboard-transport-remote-auth-method))
         (client (make-hermes-dashboard-transport-client
                  :host host :port port :base-url base-url
                  :auth-method method :auth-token token
                  :ready-promise (hermes--promise-make)
                  :callback (or callback #'ignore)))
         (generation (hermes-dashboard-transport-client-generation client))
         (endpoint (copy-sequence base-url))
         (current (lambda ()
                    (and (hermes-dashboard-transport--generation-live-p client generation)
                         (equal endpoint (hermes-dashboard-transport-client-base-url client))))))
    (hermes--promise-then
     (hermes-dashboard-transport-client-ready-promise client)
     (lambda (_value)
       (hermes-dashboard-transport--dispatch-event
        client (hermes-dashboard-transport--remote-connected-event
                (hermes-dashboard-transport--client-redacted-websocket-url
                 client)))))
    (hermes--promise-catch
     (hermes--promise-then
      (hermes-dashboard-transport--remote-auth-async
       host port base-url method token t
       (lambda (expected next)
         (hermes-dashboard-transport--startup-cancel-setter
          client expected next))
       current)
      (lambda (auth)
        (when (funcall current)
          (hermes-dashboard-transport--remote-connect client auth))))
     (lambda (reason)
       (when (funcall current)
         (hermes-dashboard-transport--fail-ready
          client (hermes-dashboard-transport--redact-secret reason)))))
    client))

(cl-defun hermes-dashboard-transport--resolve-target
    (&key host port start-mode remote-url)
  "Resolve the dashboard target from HOST, PORT, START-MODE, and REMOTE-URL.
Return a plist of :mode, :host, :port, and :remote-url, defaulting unset values
from `hermes-dashboard-transport-url'.  Shared by the start and endpoint-key
paths so they always agree on the resolved target."
  (let* ((from-url (not (or host port remote-url)))
         (target (and from-url
                      (hermes-dashboard-transport--parse-url
                       hermes-dashboard-transport-url)))
         (host (or host (plist-get target :host)))
         (port (or port (plist-get target :port)))
         (mode (hermes-dashboard-transport--resolved-start-mode
                start-mode host remote-url))
         (remote-url (or remote-url
                         (and from-url (eq mode 'remote)
                              hermes-dashboard-transport-url))))
    (list :mode mode :host host :port port :remote-url remote-url)))

(cl-defun hermes-dashboard-transport-start
    (&key callback host port command token base-environment
          start-mode remote-url remote-auth-method)
  "Start or attach to a dashboard transport and connect its WebSocket.
CALLBACK receives normalized `hermes-transport' events.  By default the target
is `hermes-dashboard-transport-url'; HOST, PORT, COMMAND, TOKEN,
BASE-ENVIRONMENT, START-MODE, REMOTE-URL, and REMOTE-AUTH-METHOD override it."
  (let* ((target (hermes-dashboard-transport--resolve-target
                  :host host :port port :start-mode start-mode
                  :remote-url remote-url))
         (host (plist-get target :host))
         (port (plist-get target :port))
         (remote-url (plist-get target :remote-url)))
    (pcase (plist-get target :mode)
      ('spawn (hermes-dashboard-transport--start-spawn
               :callback callback :host host :port port :command command
               :token token :base-environment base-environment))
      ('remote (hermes-dashboard-transport--start-remote
                :callback callback :host host :port port :token token
                :remote-url remote-url
                :remote-auth-method remote-auth-method)))))

(cl-defun hermes-dashboard-transport--endpoint-key
    (&key host port start-mode remote-url)
  "Return the registry key identifying the resolved dashboard endpoint.
HOST, PORT, START-MODE, and REMOTE-URL select the target.  Spawn-mode targets
key on their resolved host and port; remote targets key on their normalized
base URL."
  (let ((target (hermes-dashboard-transport--resolve-target
                 :host host :port port :start-mode start-mode
                 :remote-url remote-url)))
    (pcase (plist-get target :mode)
      ('spawn (list 'spawn (plist-get target :host) (plist-get target :port)))
      ('remote (hermes-dashboard-transport--base-url
                (plist-get target :host)
                (plist-get target :port)
                (plist-get target :remote-url))))))

(cl-defun hermes-dashboard-transport-acquire
    (&key callback host port command token base-environment
          start-mode remote-url remote-auth-method)
  "Return a shared dashboard client for the resolved endpoint, refcounted.
A live client already serving the endpoint is reused and its reference count
incremented; otherwise a fresh client is started, registered under the endpoint
key, and returned with a reference count of 1.  If startup reenters acquisition,
reuse the registered successor and stop the redundant startup client.
CALLBACK, HOST, PORT, COMMAND, TOKEN, BASE-ENVIRONMENT, START-MODE, REMOTE-URL,
and REMOTE-AUTH-METHOD match
`hermes-dashboard-transport-start'; CALLBACK is ignored when an existing client
is reused, since attached buffers subscribe rather than seize the callback."
  (let* ((key (hermes-dashboard-transport--endpoint-key
               :host host :port port :start-mode start-mode
               :remote-url remote-url))
         (existing (gethash key hermes-dashboard-transport--clients)))
    (when (and existing
               (not (hermes-dashboard-transport--client-viable-p existing))
               (eq (gethash key hermes-dashboard-transport--clients) existing))
      (remhash key hermes-dashboard-transport--clients)
      (setq existing nil))
    (if existing
        (progn
          (hermes-dashboard-transport--cancel-idle-timer existing)
          (cl-incf (hermes-dashboard-transport-client-refcount existing))
          existing)
      (let ((client (hermes-dashboard-transport-start
                     :callback callback :host host :port port :command command
                     :token token :base-environment base-environment
                     :start-mode start-mode :remote-url remote-url
                     :remote-auth-method remote-auth-method)))
        ;; Credential readers can recursively acquire this endpoint.  Do not
        ;; replace their registered owner with our now redundant startup.
        (setq existing (gethash key hermes-dashboard-transport--clients))
        (if (hermes-dashboard-transport--client-viable-p existing)
            (progn
              (hermes-dashboard-transport-stop client)
              ;; Stop runs callbacks: do not resurrect a retired successor.
              (unless (and (hermes-dashboard-transport--client-viable-p existing)
                           (eq existing (gethash key hermes-dashboard-transport--clients)))
                (user-error "Hermes dashboard acquisition was superseded"))
              (hermes-dashboard-transport--cancel-idle-timer existing)
              (cl-incf (hermes-dashboard-transport-client-refcount existing))
              existing)
          (unless (hermes-dashboard-transport--client-viable-p client)
            (signal 'user-error
                    '("Hermes dashboard transport failed during startup")))
          (setf (hermes-dashboard-transport-client-refcount client) 1
                (hermes-dashboard-transport-client-endpoint-key client) key)
          (puthash key client hermes-dashboard-transport--clients)
          client)))))

;;; Warm restart

(defcustom hermes-dashboard-transport-warm-restart-timeout 3
  "Seconds a warm-restart plan waits for the spawned dashboard to answer.
A dashboard that does not answer in time is BLOCKED in the plan."
  :type 'number
  :group 'hermes-dashboard-transport)

(defcustom hermes-dashboard-transport-warm-restart-hold 30
  "Seconds a warm-restart successor keeps its restarted dashboard leased.
The restored chats attach within this time; afterwards the dashboard
lives as long as they use it."
  :type 'number
  :group 'hermes-dashboard-transport)

(defun hermes-dashboard-transport--warm-restart-client (process)
  "Return the registered spawn client whose child is PROCESS, or nil."
  (cl-loop for client being the hash-values of hermes-dashboard-transport--clients
           when (eq (hermes-dashboard-transport-client-process client) process)
           return client))

(defun hermes-dashboard-transport--warm-restart-query (client methods)
  "Return the results of METHODS on CLIENT as an alist, or signal an error.
Wait at most `hermes-dashboard-transport-warm-restart-timeout' seconds."
  (let ((deadline (+ (float-time) hermes-dashboard-transport-warm-restart-timeout))
        (hermes-dashboard-transport-request-lossless-result t)
        (results nil) (failure nil))
    (dolist (method methods)
      (hermes-dashboard-transport-request
       client method nil
       (lambda (result) (push (cons method result) results))
       (lambda (reason) (setq failure (format "%s failed: %s" method reason)))))
    (while (and (not failure) (< (length results) (length methods))
                (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (cond (failure (error "%s" failure))
          ((< (length results) (length methods))
           (error "The dashboard did not answer within %s seconds"
                  hermes-dashboard-transport-warm-restart-timeout))
          (t results))))

(defun hermes-dashboard-transport--warm-restart-rows (results method key)
  "Return METHOD's explicit collection KEY in RESULTS, or signal unknown state."
  (let* ((result (cdr (assoc method results)))
         (rows (hermes-transport--get result key)))
    (unless (and (hermes-transport--object-p result)
                 (seq-some (lambda (candidate)
                             (not (eq (hermes-transport--member-value result candidate)
                                      hermes-transport--missing)))
                           (hermes-transport--key-candidates key))
                 (or (vectorp rows) (proper-list-p rows))
                 (seq-every-p #'hermes-transport--object-p rows))
      (error "%s returned unknown or malformed %s state" method key))
    (append rows nil)))

(defun hermes-dashboard-transport--warm-restart-work (client results)
  "Return a description of the work in RESULTS that a restart would lose.
CLIENT's chat buffers own the sessions bound to them; any other live
session, a running turn, an active subagent or a running background
process is work.  Return nil when there is none."
  (let ((owned (hermes-dashboard-transport-client-session-index client))
        work)
    (cl-flet ((rows (method key)
                (hermes-dashboard-transport--warm-restart-rows results method key)))
      (dolist (row (rows "session.active_list" 'sessions))
        (let ((id (hermes-transport--get row 'id))
              (status (hermes-transport--get row 'status))
              (title (or (hermes-transport--get row 'title) "")))
          (cond ((not (equal status "idle"))
                 (push (format "session %s %S is %s" id title status) work))
                ((not (gethash id owned))
                 (push (format "session %s %S is not open in this Emacs" id title)
                       work)))))
      (dolist (row (rows "delegation.status" 'active))
        (push (format "subagent %s is running"
                      (or (hermes-transport--get row 'subagent_id)
                          (hermes-transport--get row 'goal) "?"))
              work))
      (dolist (row (rows "agents.list" 'processes))
        (unless (member (hermes-transport--get row 'status) '("running" "exited"))
          (error "Agents.list returned unknown background process status"))
        (when (equal (hermes-transport--get row 'status) "running")
          (push (format "background process %s (%s) is running"
                        (hermes-transport--get row 'session_id)
                        (hermes-transport--get row 'command))
                work))))
    (and work (string-join (nreverse work) "; "))))

(defun hermes-dashboard-transport--warm-restart-entry (process)
  "Return the warm-restart declaration of the spawned dashboard PROCESS.
The dashboard and its tui_gateway die with this Emacs.  The successor
restarts it on the same endpoint when it holds no work; otherwise, or
when its state cannot be read, the plan is BLOCKED.  See the process
property `warm-restart' in the warm-restart package."
  (let* ((client (hermes-dashboard-transport--warm-restart-client process))
         (where (if client
                    (format "Hermes dashboard on %s:%s"
                            (hermes-dashboard-transport-client-host client)
                            (hermes-dashboard-transport-client-port client))
                  "Hermes dashboard")))
    (condition-case err
        (progn
          (unless (and client (hermes-dashboard-transport-client-ready-p client))
            (error "It is not connected, so its sessions cannot be checked"))
          (if-let* ((work (hermes-dashboard-transport--warm-restart-work
                           client
                           (hermes-dashboard-transport--warm-restart-query
                            client '("session.active_list" "delegation.status"
                                     "agents.list")))))
              (list :strategy 'blocked
                    :reason (format "%s has work a restart would kill: %s" where work))
            (list :strategy 'handler
                  :reason (format "%s restarts after the handoff; open chats reattach"
                                  where)
                  :restore #'hermes-dashboard-transport-warm-restart-restore
                  :data (list :host (hermes-dashboard-transport-client-host client)
                              :port (hermes-dashboard-transport-client-port client)
                              :command (car (process-command process))
                              :pid (process-id process)))))
      (error (list :strategy 'blocked
                   :reason (format "%s: %s" where (error-message-string err)))))))

(defun hermes-dashboard-transport--warm-restart-orphan-p (pid port)
  "Return non-nil when PID is a Hermes dashboard still serving PORT."
  (when-let* ((attributes (and pid (process-attributes pid)))
              (args (alist-get 'args attributes)))
    (and (string-match-p "\\_<dashboard\\_>" args)
         (string-match-p (format "--port %d\\_>" port) args))))

(defun hermes-dashboard-transport-warm-restart-restore (data)
  "Restart the dashboard described by DATA in the warm-restart successor.
A predecessor dashboard that outlived its Emacs on the same port is
stopped first.  The new dashboard is started before the restored chats
reattach, which then share it; its own lease is released after
`hermes-dashboard-transport-warm-restart-hold' seconds."
  (let ((pid (plist-get data :pid))
        (port (plist-get data :port)))
    (when (hermes-dashboard-transport--warm-restart-orphan-p pid port)
      (signal-process pid 'term)
      (let ((deadline (+ (float-time) 5)))
        (while (and (process-attributes pid) (< (float-time) deadline))
          (sleep-for 0.05)))
      (when (process-attributes pid) (signal-process pid 'kill)))
    (let ((client (hermes-dashboard-transport-acquire
                   :host (plist-get data :host) :port port
                   :command (plist-get data :command)
                   :start-mode 'spawn :callback #'ignore)))
      (when (hermes-dashboard-transport-client-p client)
        (run-at-time hermes-dashboard-transport-warm-restart-hold nil
                     #'hermes-dashboard-transport-release client))
      client)))

;;; Idle close and release

(defun hermes-dashboard-transport--cancel-idle-timer (client)
  "Cancel CLIENT's pending idle-close timer, if any."
  (when-let* ((timer (hermes-dashboard-transport-client-idle-timer client)))
    (when (timerp timer)
      (cancel-timer timer))
    (setf (hermes-dashboard-transport-client-idle-timer client) nil)))

(defun hermes-dashboard-transport--idle-close (client)
  "Stop CLIENT when it is still idle after the idle-close delay elapses.
A re-acquire before the timer fires cancels it, so CLIENT is torn down only when
no buffer reattached."
  (when (and (hermes-dashboard-transport-client-p client)
             (zerop (or (hermes-dashboard-transport-client-refcount client) 0)))
    (setf (hermes-dashboard-transport-client-idle-timer client) nil)
    (hermes-dashboard-transport-stop
     client "Hermes dashboard transport stopped")))

(defun hermes-dashboard-transport--release-idle-client (client)
  "Stop CLIENT now, or after the idle-close delay when one is configured."
  (if (and (numberp hermes-dashboard-transport-idle-close-delay)
           (> hermes-dashboard-transport-idle-close-delay 0))
      (progn
        (hermes-dashboard-transport--cancel-idle-timer client)
        (setf (hermes-dashboard-transport-client-idle-timer client)
              (hermes-dashboard-transport--schedule
               hermes-dashboard-transport-idle-close-delay
               #'hermes-dashboard-transport--idle-close client)))
    (hermes-dashboard-transport-stop
     client "Hermes dashboard transport stopped")))

(defun hermes-dashboard-transport-release (client)
  "Drop one reference to shared CLIENT; tear it down at zero references.
With `hermes-dashboard-transport-idle-close-delay' set, the last release keeps
CLIENT warm for that delay instead of stopping immediately.  Return the
remaining reference count, or nil when CLIENT is not a client."
  (when (hermes-dashboard-transport-client-p client)
    (if (hermes-dashboard-transport-client-stopping-p client)
        0
      (let ((count (max 0 (1- (or (hermes-dashboard-transport-client-refcount client)
                                  0)))))
        (setf (hermes-dashboard-transport-client-refcount client) count)
        (when (zerop count)
          (hermes-dashboard-transport--release-idle-client client))
        count))))

;;; Heartbeat

(defvar hermes-dashboard-transport-ping-function
  (lambda (websocket)
    (hermes-dashboard-transport--require-websocket)
    (websocket-send websocket (make-websocket-frame :opcode 'ping :completep t)))
  "Function sending a keepalive ping frame on a websocket.
Called with the websocket object.  Tests rebind it to capture pings without a
live socket.")

(defun hermes-dashboard-transport--send-ping (client)
  "Send a keepalive ping frame on CLIENT's websocket, ignoring send errors."
  (when-let* ((websocket (hermes-dashboard-transport-client-websocket client)))
    (ignore-errors (funcall hermes-dashboard-transport-ping-function websocket))))

(defun hermes-dashboard-transport--cancel-heartbeat (client)
  "Cancel CLIENT's pending heartbeat timer, if any."
  (when-let* ((timer (hermes-dashboard-transport-client-heartbeat-timer client)))
    (when (timerp timer)
      (cancel-timer timer))
    (setf (hermes-dashboard-transport-client-heartbeat-timer client) nil)))

(defun hermes-dashboard-transport--arm-heartbeat (client)
  "Schedule CLIENT's next keepalive ping when heartbeats are enabled.
A no-op unless `hermes-dashboard-transport-heartbeat-interval' is a positive
number and CLIENT still has an open WebSocket."
  (hermes-dashboard-transport--cancel-heartbeat client)
  (when (and (numberp hermes-dashboard-transport-heartbeat-interval)
             (> hermes-dashboard-transport-heartbeat-interval 0)
             (hermes-dashboard-transport-client-websocket client))
    (setf (hermes-dashboard-transport-client-heartbeat-timer client)
          (hermes-dashboard-transport--schedule
           hermes-dashboard-transport-heartbeat-interval
           #'hermes-dashboard-transport--heartbeat-tick client))))

(defun hermes-dashboard-transport--heartbeat-tick (client)
  "Send a keepalive ping on CLIENT and schedule the next one.
Self-terminating: once CLIENT's WebSocket is gone the chain stops re-arming."
  (when (hermes-dashboard-transport-client-websocket client)
    (hermes-dashboard-transport--send-ping client)
    (hermes-dashboard-transport--arm-heartbeat client)))

;;; Event dispatch and frame handling

(defun hermes-dashboard-transport--emit-error (client message &optional method code)
  "Emit a normalized dashboard error MESSAGE for CLIENT."
  (let ((event (list :type 'error :event "jsonrpc.error" :content message)))
    (when method
      (setq event (plist-put event :method method)))
    (when code
      (setq event (plist-put event :code code)))
    (hermes-dashboard-transport--dispatch-event client event)))

(defun hermes-dashboard-transport--store-session-result (_client _method _result)
  "No-op retained for the response path.
Session identifiers live buffer-locally in each chat buffer; the shared
client is transport-only and must not accumulate session identity from
`session.create'/`session.resume' responses, or two buffers sharing one
socket would clobber each other's session state."
  nil)

(defun hermes-dashboard-transport--response-result (frame text request)
  "Return (t . RESULT) or (nil . MESSAGE) for FRAME, TEXT and REQUEST.
An opted-in REQUEST requires original serialized TEXT, not a decoded frame."
  (if (not (plist-get request :lossless-result))
      (cons t (hermes-transport--get frame 'result))
    (condition-case nil
        (progn
          (unless (stringp text)
            (error "Missing serialized inventory response"))
          (cons t (gethash "result" (hermes-transport-json-parse-lossless text))))
      (error (cons nil "Invalid serialized Hermes inventory response")))))

(defun hermes-dashboard-transport--resolve-response (client frame &optional text)
  "Resolve CLIENT's pending request represented by FRAME and original TEXT."
  (let* ((id (hermes-dashboard-transport--frame-id frame))
         (table (hermes-dashboard-transport-client-pending client))
         (pending (and id table (gethash id table)))
         (method (plist-get pending :method))
         (generation (hermes-dashboard-transport-client-generation client))
         (socket (hermes-dashboard-transport-client-websocket client)))
    (when pending
      (let ((decoded (hermes-dashboard-transport--response-result frame text pending))
            (resolve (plist-get pending :resolve)))
        (hermes-dashboard-transport--take-pending client id)
        (if (car decoded)
            (progn
              (hermes-dashboard-transport--store-session-result client method (cdr decoded))
              (when resolve
                (hermes-dashboard-transport--call-request-callback
                 client method resolve (cdr decoded)))
              (when (member method '("session.resume" "session.activate" "session.events.since"))
                (dolist (request (append (hermes-transport--get (cdr decoded) 'open_requests) nil))
                  (when (and (eql generation (hermes-dashboard-transport-client-generation client))
                             (eq socket (hermes-dashboard-transport-client-websocket client)))
                    (hermes-dashboard-transport--handle-server-request client request)))))
          (hermes-dashboard-transport--reject-pending-request client pending (cdr decoded)))))))

(defun hermes-dashboard-transport--reject-response (client frame)
  "Reject CLIENT's pending request represented by error response FRAME."
  (let* ((id (hermes-dashboard-transport--frame-id frame))
         (pending (and id (hermes-dashboard-transport--take-pending client id)))
         (method (plist-get pending :method))
         (code (hermes-dashboard-transport--response-error-code frame))
         (text (hermes-dashboard-transport--normalized-error-message
                client (hermes-dashboard-transport--response-error-message frame)))
         ;; An empty string cannot carry the routing properties below.
         ;; Only an integer code is shown, and the fallback is redacted too.
         (message
          (propertize
           (cond ((not (string-empty-p text)) text)
                 ((integerp code)
                  (hermes-dashboard-transport--normalized-error-message
                   client (format "JSON-RPC error %d" code)))
                 (t "Hermes dashboard request failed"))
           'hermes-rpc-code code 'hermes-rpc-method method))
         handled)
    (when pending
      (when-let* ((reject (plist-get pending :reject)))
        (setq handled t)
        (hermes-dashboard-transport--call-request-callback
         client method reject
         (if (plist-get pending :structured-error)
             `((code . ,code) (message . ,message)
               (data . ,(hermes-transport--get
                         (hermes-transport--get frame 'error) 'data)))
           message))))
    ;; Like successful responses, errors need a pending request owner.
    (when (and pending (not handled))
      (hermes-dashboard-transport--emit-error client message method code))))

(defun hermes-dashboard-transport--arm-reconnect-reset (client current)
  "Reset CLIENT's budget after sustained readiness under predicate CURRENT.
Use a retirement-only subscription to cancel the timer on stop or replacement."
  (let ((active t) token timer)
    (cl-labels ((retire ()
                 (setq active nil)
                 (hermes-dashboard-transport-unsubscribe client token)
                 (when timer
                   (hermes-dashboard-transport--attempt #'cancel-timer timer))))
      (setq token (hermes-dashboard-transport-subscribe client nil #'retire)
            timer (hermes-dashboard-transport--schedule
                   hermes-dashboard-transport-reconnect-stable-period
                   (lambda ()
                     (when (and active (funcall current)
                                (hermes-dashboard-transport-client-ready-p client))
                       (setf (hermes-dashboard-transport-client-reconnect-attempts client) 0))
                     (retire))))
      ;; A scheduler can reenter retirement before returning its timer.
      (unless active
        (hermes-dashboard-transport--attempt #'cancel-timer timer)))))

(defun hermes-dashboard-transport--arm-ready-heartbeat (client socket heartbeat current)
  "Arm CLIENT's ready SOCKET, replacing HEARTBEAT under predicate CURRENT.
The caller clears the heartbeat slot before cancelling the old timer.
Cancel the new timer if scheduling retires the captured readiness owner."
  (when heartbeat (hermes-dashboard-transport--attempt #'cancel-timer heartbeat))
  (when (and (funcall current) socket
             (numberp hermes-dashboard-transport-heartbeat-interval)
             (> hermes-dashboard-transport-heartbeat-interval 0))
    (let ((timer (hermes-dashboard-transport--schedule
                  hermes-dashboard-transport-heartbeat-interval
                  (lambda ()
                    (when (funcall current)
                      (hermes-dashboard-transport--heartbeat-tick client))))))
      (if (funcall current)
          (setf (hermes-dashboard-transport-client-heartbeat-timer client) timer)
        (hermes-dashboard-transport--attempt #'cancel-timer timer)))))

(defun hermes-dashboard-transport--complete-ready (client frame)
  "Complete CLIENT's entered ready FRAME without advancing a replacement."
  (let* ((generation (hermes-dashboard-transport-client-generation client))
         (socket (hermes-dashboard-transport-client-websocket client))
         (ready (hermes-dashboard-transport-client-ready-promise client))
         (reconnecting (hermes-dashboard-transport-client-reconnecting-p client))
         (heartbeat (hermes-dashboard-transport-client-heartbeat-timer client))
         (recipients (plist-get (hermes-dashboard-transport--stop-snapshot
                                 client "" nil t) :event-fns))
         (current
          (lambda ()
            (and (= generation (hermes-dashboard-transport-client-generation client))
                 (eq socket (hermes-dashboard-transport-client-websocket client))
                 (eq ready (hermes-dashboard-transport-client-ready-promise client))
                 (hermes-dashboard-transport--current-registry-owner-p client)
                 (not (hermes-dashboard-transport-client-stopping-p client))
                 (or (not reconnecting)
                     ;; Readiness is socket-owned; its budget can reset
                     ;; without retiring this completion or its heartbeat.
                     (hermes-dashboard-transport--reconnect-current-p
                      client generation
                      (hermes-dashboard-transport-client-reconnect-attempts client)))))))
    (when reconnecting
      (cl-incf (hermes-dashboard-transport-client-reconnect-attempts client)))
    (setf (hermes-dashboard-transport-client-ready-p client) t
          (hermes-dashboard-transport-client-reconnecting-p client) nil
          (hermes-dashboard-transport-client-heartbeat-timer client) nil)
    (hermes-dashboard-transport--arm-ready-heartbeat client socket heartbeat current)
    (when reconnecting
      (dolist (fn recipients)
        (when (funcall current)
          (hermes-dashboard-transport--attempt
           fn '(:type status :status "reconnected" :content "Hermes dashboard reconnected")))))
    (when (and socket (funcall current))
      (hermes-dashboard-transport--negotiate-server-requests client current))
    (when (and (funcall current) ready)
      (hermes-dashboard-transport--attempt #'hermes--promise-resolve ready client))
    (dolist (event (hermes-dashboard-transport--normalize-event-frame frame))
      (dolist (fn recipients)
        (when (funcall current)
          (hermes-dashboard-transport--attempt fn event)
          (funcall current))))
    (when (and reconnecting (funcall current))
      (hermes-dashboard-transport--arm-reconnect-reset client current))))

(defun hermes-dashboard-transport--handle-event-frame (client frame)
  "Dispatch JSON-RPC event FRAME to CLIENT's callback."
  (pcase (hermes-transport--get (hermes-transport--get frame 'params) 'type)
    ("gateway.ready" (hermes-dashboard-transport--complete-ready client frame))
    ("request.cancel"
     (hermes-dashboard-transport--cancel-server-request
      client (hermes-transport--get frame 'params)))
    (_ (dolist (event (hermes-dashboard-transport--normalize-event-frame frame))
         (hermes-dashboard-transport--dispatch-event client event)))))

(defun hermes-dashboard-transport--handle-frame (client text)
  "Handle inbound JSON-RPC TEXT or frame alist for CLIENT."
  (condition-case err
      (let ((frame (hermes-dashboard-transport--decode-frame text)))
        (pcase (hermes-dashboard-transport--frame-kind frame)
          ('request (hermes-dashboard-transport--handle-server-request client frame))
          ('response (hermes-dashboard-transport--resolve-response client frame text))
          ('error-response (hermes-dashboard-transport--reject-response client frame))
          ('event (hermes-dashboard-transport--handle-event-frame client frame))
          (_ (hermes-dashboard-transport--emit-error
              client "Unknown Hermes dashboard frame"))))
    (error
     (hermes-dashboard-transport--emit-error
      client
      (format "Invalid Hermes dashboard frame: %s"
              (hermes-dashboard-transport--condition-message client err))))))

(defun hermes-dashboard-transport--stop-spawn-clients-on-exit ()
  "Stop every registered dashboard client that owns a spawned process."
  (let ((clients
         (delete-dups
          (cl-remove-if-not
           (lambda (client)
             (and (hermes-dashboard-transport-client-p client)
                  (hermes-dashboard-transport-client-process client)))
           (hash-table-values hermes-dashboard-transport--clients)))))
    (mapc #'hermes-dashboard-transport-stop clients)
    (length clients)))

(add-hook 'kill-emacs-hook
          #'hermes-dashboard-transport--stop-spawn-clients-on-exit)

(provide 'hermes-dashboard-transport)
;;; hermes-dashboard-transport.el ends here
