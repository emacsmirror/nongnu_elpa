;;; hermes-dashboard-api.el --- HTTP and URL layer for the Hermes dashboard  -*- lexical-binding: t; -*-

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

;; The HTTP/REST bottom of the dashboard stack, split out of
;; `hermes-dashboard-transport' (which requires this file): the dashboard
;; URL options, URL/WebSocket endpoint builders, secret redaction, the
;; promise-based url.el HTTP plumbing, the client struct (the data model;
;; the connection lifecycle stays in the transport), the REST API and its
;; auth, the profile/model caches, and remote credential resolution.
;; Symbol names keep the `hermes-dashboard-transport-' prefix so callers
;; were unaffected by the move.  Everything WebSocket- and process-shaped
;; -- spawn, connect, reconnect, JSON-RPC correlation, event dispatch --
;; belongs in `hermes-dashboard-transport', not here.

;;; Code:

(require 'cl-lib)
(require 'epg nil t)
(require 'epa-file nil t)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'url)
(require 'url-parse)
(require 'url-util)
(require 'hermes-transport)
(require 'hermes-promise)

;;; Options

(define-obsolete-variable-alias 'hermes-dashboard-transport-remote-url
  'hermes-dashboard-transport-url "0.1.0")

(defcustom hermes-dashboard-transport-url "http://127.0.0.1:9119"
  "Address of the Hermes dashboard used for chat sessions.
One URL covers both local and remote dashboards:

- The default `http://127.0.0.1:9119' is the Hermes dashboard's standard
  address.  With the default `remote' start mode it attaches to a dashboard
  already served there, such as the gateway-supervised webapp.
- A loopback URL under `auto' start mode spawns a local dashboard bound to
  that host and port; a non-loopback URL attaches to that already-running
  dashboard.
- `https://' and a reverse-proxy path prefix are supported, for example
  `https://example.test/hermes'.

Use `hermes-dashboard-transport-start-mode' to force spawn or remote attach."
  :type 'string
  :group 'hermes-dashboard-transport)

(defcustom hermes-instances nil
  "Named Hermes dashboard instances.
Each entry is either the legacy (NAME . URL) pair or a typed plist with
`:id', `:name', and `:url'.  The stable id is local client identity; Hermes
Agent receives the same requests as before and needs no matching server field.
When nil, `hermes-dashboard-transport-url' is available as the legacy instance
named `default'."
  :type '(repeat
          (choice
           (cons :tag "Legacy instance"
                 (string :tag "Name")
                 (string :tag "Dashboard URL"))
           (list :tag "Typed instance"
                 (const :format "" :id)
                 (string :tag "Stable ID")
                 (const :format "" :name)
                 (string :tag "Display name")
                 (const :format "" :url)
                 (string :tag "Dashboard URL"))))
  :group 'hermes-dashboard-transport)

(defvar-local hermes-instance nil
  "Hermes instance owned by the current buffer.
The value is a legacy (NAME . URL) pair or a typed identity plist.")

(defun hermes-instance--nonempty-string-p (value)
  "Return non-nil when VALUE is a nonempty string."
  (and (stringp value)
       (not (string-empty-p (string-trim value)))))

(defun hermes-instance--typed-p (instance)
  "Return non-nil when INSTANCE is a typed identity candidate."
  (and (proper-list-p instance)
       (keywordp (car instance))))

(defun hermes-instance--typed-shape-p (instance)
  "Return non-nil when INSTANCE has each supported typed field once."
  (and (hermes-instance--typed-p instance)
       (= (length instance) 6)
       (let ((keys (list (nth 0 instance)
                         (nth 2 instance)
                         (nth 4 instance))))
         (and (seq-every-p #'keywordp keys)
              (= (seq-count (lambda (key) (eq key :id)) keys) 1)
              (= (seq-count (lambda (key) (eq key :name)) keys) 1)
              (= (seq-count (lambda (key) (eq key :url)) keys) 1)))))

(defun hermes-instance--valid-p (instance)
  "Return non-nil when INSTANCE is a valid Hermes instance value."
  (if (hermes-instance--typed-p instance)
      (and (hermes-instance--typed-shape-p instance)
           (seq-every-p #'hermes-instance--nonempty-string-p
                        (list (plist-get instance :id)
                              (plist-get instance :name)
                              (plist-get instance :url))))
    (and (consp instance)
         (hermes-instance--nonempty-string-p (car instance))
         (hermes-instance--nonempty-string-p (cdr instance)))))

(defun hermes-instance-id (instance)
  "Return INSTANCE's stable client-local identity."
  (if (hermes-instance--typed-p instance)
      (plist-get instance :id)
    (car instance)))

(defun hermes-instance-name (instance)
  "Return INSTANCE's display name."
  (if (hermes-instance--typed-p instance)
      (plist-get instance :name)
    (car instance)))

(defun hermes-instance-url (instance)
  "Return INSTANCE's dashboard URL."
  (if (hermes-instance--typed-p instance)
      (plist-get instance :url)
    (cdr instance)))

(defun hermes-instance-configured ()
  "Return configured legacy or typed Hermes instances.
Fall back to the existing dashboard URL as the legacy instance named
`default'.  Stable ids and display names must each be unique."
  (let* ((instances (or hermes-instances
                        (list (cons "default"
                                    hermes-dashboard-transport-url))))
         (invalid-index
          (cl-position-if-not #'hermes-instance--valid-p instances)))
    (when invalid-index
      (user-error "Invalid Hermes instance: %S"
                  (nth invalid-index instances)))
    (let ((ids (mapcar #'hermes-instance-id instances))
          (names (mapcar #'hermes-instance-name instances)))
      (unless (= (length ids) (length (delete-dups (copy-sequence ids))))
        (user-error "Hermes instance ids must be unique"))
      (unless (= (length names) (length (delete-dups (copy-sequence names))))
        (user-error "Hermes instance names must be unique")))
    (copy-tree instances)))

(defun hermes-instance-multiple-p ()
  "Return non-nil when more than one Hermes instance is configured."
  (> (length (hermes-instance-configured)) 1))

(defun hermes-instance-context ()
  "Return the current unambiguous Hermes instance, or nil.
Unlike `hermes-instance-resolve', this never prompts."
  (let ((instances (hermes-instance-configured)))
    (if hermes-instances
        (or (and (hermes-instance--valid-p hermes-instance)
                 hermes-instance)
            (and (= (length instances) 1) (car instances)))
      (car instances))))

(defun hermes-instance-resolve ()
  "Return the Hermes instance for the current operation.
Use the current buffer's instance first.  Select the sole configured instance
without prompting, or prompt when multiple configured instances are available."
  (or (hermes-instance-context)
      (let* ((instances (hermes-instance-configured))
             (name (completing-read "Hermes instance: "
                                    (mapcar #'hermes-instance-name instances)
                                    nil t)))
        (seq-find (lambda (instance)
                    (equal (hermes-instance-name instance) name))
                  instances))))

(defcustom hermes-dashboard-transport-http-timeout 30
  "Seconds before a dashboard REST/HTTP request gives up.
Bounds both the synchronous fallback and the asynchronous request path so a
slow or unreachable dashboard cannot hang a chat or list buffer forever."
  :type 'number
  :group 'hermes-dashboard-transport)

;;; URLs and WebSocket endpoints

(defun hermes-dashboard-transport--host-for-url (host)
  "Return HOST formatted for inclusion in a URL authority."
  (if (and (stringp host)
           (string-match-p ":" host)
           (not (string-prefix-p "[" host)))
      (format "[%s]" host)
    host))

(defun hermes-dashboard-transport--normalize-base-url (base-url)
  "Return normalized dashboard BASE-URL, or nil when BASE-URL is empty."
  (and-let* ((url (and (stringp base-url) (string-trim base-url)))
             ((not (string-empty-p url))))
    (let* ((parsed (url-generic-parse-url url))
           (path-and-query (url-path-and-query parsed)))
      (unless (member (url-type parsed) '("http" "https"))
        (user-error "Hermes remote dashboard URL must start with http:// or https://"))
      (unless (url-host parsed)
        (user-error "Hermes remote dashboard URL must include a host"))
      (when (or (url-user parsed) (url-password parsed))
        (user-error "Hermes remote dashboard URL must not include username or password"))
      (when (or (cdr path-and-query) (url-target parsed))
        (user-error "Hermes remote dashboard URL must not include query string or fragment")))
    (replace-regexp-in-string "/+\\'" "" url)))

(defun hermes-dashboard-transport--base-url (host port &optional remote-url)
  "Return dashboard HTTP base URL from HOST, PORT, or REMOTE-URL."
  (or (hermes-dashboard-transport--normalize-base-url remote-url)
      (progn
        (unless port
          (user-error
           "Set `hermes-dashboard-transport-url' for remote dashboard attach"))
        (format "http://%s:%d"
                (hermes-dashboard-transport--host-for-url host) port))))

(defun hermes-dashboard-transport--api-url (base-url path)
  "Return dashboard API URL by appending PATH to BASE-URL."
  (concat (hermes-dashboard-transport--normalize-base-url base-url) path))

(defun hermes-dashboard-transport--parse-url (url)
  "Return a plist of :host and :port parsed from dashboard URL."
  (let ((normalized (hermes-dashboard-transport--normalize-base-url url)))
    (unless normalized
      (user-error "Set `hermes-dashboard-transport-url' to an http(s) dashboard URL"))
    (let ((parsed (url-generic-parse-url normalized)))
      (list :host (url-host parsed) :port (url-port parsed)))))

(defun hermes-dashboard-transport--websocket-endpoint-for
    (host port path &optional remote-url)
  "Return the dashboard WebSocket endpoint for PATH from HOST, PORT, or REMOTE-URL."
  (let ((base-url (hermes-dashboard-transport--base-url host port remote-url)))
    (concat (cond
             ((string-prefix-p "https://" base-url)
              (concat "wss://" (substring base-url 8)))
             ((string-prefix-p "http://" base-url)
              (concat "ws://" (substring base-url 7)))
             (t (user-error "Hermes remote dashboard URL must use http or https")))
            path)))

(defun hermes-dashboard-transport--websocket-endpoint
    (host port &optional remote-url)
  "Return the JSON-RPC dashboard WebSocket endpoint from HOST, PORT, or REMOTE-URL."
  (hermes-dashboard-transport--websocket-endpoint-for
   host port "/api/ws" remote-url))

(defun hermes-dashboard-transport--websocket-url
    (host port secret &optional remote-url query-param)
  "Return authenticated dashboard WebSocket URL for SECRET.
HOST and PORT derive the default base URL.  REMOTE-URL overrides that base.
QUERY-PARAM defaults to `token'."
  (format "%s?%s=%s"
          (hermes-dashboard-transport--websocket-endpoint host port remote-url)
          (or query-param "token")
          (url-hexify-string secret)))

(defun hermes-dashboard-transport--redacted-websocket-url
    (host port &optional remote-url query-param)
  "Return a safe WebSocket URL for HOST, PORT, REMOTE-URL, and QUERY-PARAM."
  (format "%s?%s=<redacted>"
          (hermes-dashboard-transport--websocket-endpoint host port remote-url)
          (or query-param "token")))

(defconst hermes-dashboard-transport--kanban-events-path
  "/api/plugins/kanban/events"
  "Dashboard WebSocket path for the kanban live-events tail.")

(defun hermes-dashboard-transport--swap-websocket-path (url path)
  "Return URL with its `/api/ws' endpoint segment replaced by PATH.
The credential query string after the endpoint is preserved untouched, so the
token or ticket is never reconstructed."
  (replace-regexp-in-string "/api/ws\\(\\?\\|\\'\\)"
                            (concat path "\\1") url t))

(defun hermes-dashboard-transport--query-pair (key value)
  "Return KEY=VALUE percent-encoded for a URL query string."
  (format "%s=%s"
          (url-hexify-string (format "%s" key))
          (url-hexify-string (format "%s" value))))

(defun hermes-dashboard-transport--append-url-query (url params)
  "Return URL with PARAMS, an alist, appended as `&key=value' query pairs.
Pairs whose value is nil are dropped; keys and values are percent-encoded."
  (concat url
          (mapconcat
           (lambda (kv)
             (concat "&" (hermes-dashboard-transport--query-pair
                          (car kv) (cdr kv))))
           (seq-filter #'cdr params) "")))

;;; Secret redaction

(defun hermes-dashboard-transport--secret-list (secrets)
  "Return the non-empty string secrets contained in SECRETS.
SECRETS may be a proper list, an improper list, or a single value, so a
malformed slot never aborts the teardown-path redaction this guards."
  (let (result)
    (while (consp secrets)
      (let ((secret (car secrets)))
        (when (and (stringp secret) (not (string-empty-p secret)))
          (push secret result)))
      (setq secrets (cdr secrets)))
    (when (and (stringp secrets) (not (string-empty-p secrets)))
      (push secrets result))
    (nreverse result)))

(defun hermes-dashboard-transport--redact-secret (text &optional secrets)
  "Return TEXT with dashboard URL credentials and SECRETS redacted.
For a structured HTTP condition, return only its display message.
Each secret is also matched in its JSON-escaped spelling, since request
bodies travel JSON-serialized and an error may echo the escaped form."
  (let ((message (pcase text
                   (`(hermes-dashboard-http-error ,message ,_status) message)
                   ((pred stringp) text)
                   (_ (format "%s" text)))))
    (setq message
          (replace-regexp-in-string
           "\\([?&]\\(?:token\\|ticket\\|internal\\)=\\)[^&[:space:])\"']+"
           "\\1<redacted>" message t nil))
    (setq message
          (replace-regexp-in-string
           "\\(HERMES_DASHBOARD_SESSION_TOKEN=\\)[^[:space:])\"']+"
           "\\1<redacted>" message t nil))
    (dolist (secret (hermes-dashboard-transport--secret-list secrets))
      (setq message (string-replace secret "<redacted>" message))
      (let ((escaped (substring (json-encode secret) 1 -1)))
        (unless (equal escaped secret)
          (setq message (string-replace escaped "<redacted>" message)))))
    message))


;;; HTTP requests

(define-error 'hermes-dashboard-http-error "Dashboard HTTP error" 'user-error)

(defun hermes-dashboard-transport--json-body (text)
  "Return JSON object parsed from TEXT, or nil for an empty body."
  (unless (string-empty-p (string-trim (or text "")))
    (hermes-transport-json-parse text)))

(defun hermes-dashboard-transport--json-error-message (value)
  "Return a human-facing error message extracted from JSON VALUE."
  (cond
   ((hermes-transport--scalar-string value))
   ((hermes-transport--object-p value)
    (hermes-dashboard-transport--json-error-message
     (hermes-transport--get-any value '(detail message error msg title))))
   ((consp value)
    (when-let* ((messages (delq nil
                                (mapcar #'hermes-dashboard-transport--json-error-message
                                        value))))
      (string-join messages "; ")))))

(defun hermes-dashboard-transport--http-error-detail (body-text)
  "Return backend error detail parsed from HTTP BODY-TEXT, or nil."
  (when-let* ((body (condition-case nil
                        (hermes-dashboard-transport--json-body body-text)
                      (error nil)))
              (message (hermes-dashboard-transport--json-error-message body))
              (trimmed (string-trim message)))
    (unless (string-empty-p trimmed)
      trimmed)))

(defun hermes-dashboard-transport--parse-http-response-buffer (buffer)
  "Return plist parsed from url.el response BUFFER."
  (with-current-buffer buffer
    (goto-char (point-min))
    (let ((status (and (looking-at "HTTP/[0-9.]+ \\([0-9]+\\)")
                       (string-to-number (match-string 1))))
          headers header-end body-start body)
      (if (re-search-forward "\r?\n\r?\n" nil t)
          (setq header-end (match-beginning 0)
                body-start (point))
        (setq header-end (point-max)
              body-start (point-max)))
      (dolist (line (split-string
                     (buffer-substring-no-properties (point-min) header-end)
                     "\r?\n" t))
        (when (string-match "\\`\\([^:]+\\):[ \t]*\\(.*\\)\\'" line)
          (push (cons (downcase (match-string 1 line))
                      (match-string 2 line))
                headers)))
      (setq body (buffer-substring-no-properties body-start (point-max)))
      (list :status status
            :headers (nreverse headers)
            :body-text body))))

(defun hermes-dashboard-transport--http-result (response safe-url secrets)
  "Interpret parsed RESPONSE from SAFE-URL, redacting SECRETS in errors.
Return (ok . RESPONSE) with the JSON `:body' filled in on a 2xx status, or
\(error . CONDITION) otherwise.  HTTP conditions retain the sanitized
message and numeric status as (hermes-dashboard-http-error MESSAGE STATUS)."
  (let ((status (plist-get response :status)))
    (if (and status (<= 200 status 299))
        (condition-case err
            (cons 'ok (plist-put response :body
                                 (hermes-dashboard-transport--json-body
                                  (plist-get response :body-text))))
          (error
           (cons 'error
                 (list 'hermes-dashboard-http-error
                       (format "Hermes dashboard returned a non-JSON body at %s (HTTP %s): %s"
                               safe-url status
                               (hermes-dashboard-transport--redact-secret
                                (error-message-string err) secrets))
                       status))))
      (let ((detail (hermes-dashboard-transport--http-error-detail
                     (plist-get response :body-text))))
        (cons 'error
              (list 'hermes-dashboard-http-error
                    (if detail
                        (format "Hermes dashboard request failed at %s (HTTP %s): %s"
                                safe-url (or status "unknown")
                                (hermes-dashboard-transport--redact-secret
                                 detail secrets))
                      (format "Hermes dashboard request failed at %s (HTTP %s)"
                              safe-url (or status "unknown")))
                    status))))))

(defun hermes-dashboard-transport--settle-http-response
    (promise status buffer safe-url secrets)
  "Settle PROMISE from url.el STATUS and response BUFFER for SAFE-URL.
SECRETS are redacted from any error message.  An `http' STATUS error is
NOT taken at face value: url.el reports every 4xx/5xx that way (its
`error-message-string' is the useless \"peculiar error: N\"), while the
response buffer still holds the backend's JSON error detail -- so those
fall through to the body parser and reject with the HTTP condition."
  (if-let* ((error-data (plist-get status :error))
            ((not (eq (nth 1 error-data) 'http))))
      (hermes--promise-reject
       promise (format "Hermes dashboard request failed at %s: %s"
                       safe-url
                       (hermes-dashboard-transport--redact-secret
                        (error-message-string error-data) secrets)))
    (pcase (hermes-dashboard-transport--http-result
            (hermes-dashboard-transport--parse-http-response-buffer buffer)
            safe-url secrets)
      (`(ok . ,response) (hermes--promise-resolve promise response))
      (`(error . ,condition) (hermes--promise-reject promise condition)))))

(defun hermes-dashboard-transport--http-explicit-auth-headers (headers)
  "Return HEADERS with explicit authorization policy for url.el.
An empty Authorization header disables url.el's ambient origin credentials and
401 challenge replay.  Dashboard authentication is owned by this client,
not by url.el's implicit credential readers.  Canonicalize the field name
because url.el checks it case-sensitively, unlike HTTP."
  (if-let* ((authorization (assoc-string "Authorization" headers t)))
      (cons (cons "Authorization" (or (cdr authorization) ""))
            (remq authorization headers))
    (cons '("Authorization" . "") headers)))

(defun hermes-dashboard-transport--close-http-buffer (buffer)
  "Quietly close BUFFER and its live process."
  (when (buffer-live-p buffer)
    (when-let* ((process (ignore-errors (get-buffer-process buffer))))
      (when (ignore-errors (process-live-p process))
        (ignore-errors (delete-process process))))
    (ignore-errors (kill-buffer buffer))))

(defun hermes-dashboard-transport--settle-bootstrap-response
    (promise status buffer kind)
  "Settle bootstrap PROMISE from STATUS and BUFFER for KIND.
Never echo response content in an error."
  (let ((response (hermes-dashboard-transport--parse-http-response-buffer buffer)))
    (if (or (plist-get status :error) (not (eql (plist-get response :status) 200)))
        (hermes--promise-reject promise "Dashboard token discovery failed")
      (hermes--promise-resolve
       promise (if (eq kind 'status)
                   (plist-put response :body
                              (hermes-dashboard-transport--json-body
                               (plist-get response :body-text)))
                 response)))))

(cl-defun hermes-dashboard-transport--default-http-request-async
    (url &key (method "GET") headers data secrets timeout
         cancel-setter cancel-expected bootstrap)
  "Fetch URL with METHOD, HEADERS, and DATA asynchronously using url.el.
Return a promise of the response plist; SECRETS are redacted from any error.
HTTP failures reject with (hermes-dashboard-http-error MESSAGE STATUS);
other failures reject with a display string.
TIMEOUT overrides `hermes-dashboard-transport-http-timeout' when non-nil.
CANCEL-SETTER replaces CANCEL-EXPECTED with this request's cancellation owner.
BOOTSTRAP disables redirects, proxy, disk caching, and error-body output;
it returns raw HTML, or JSON when its value is `status'."
  (let ((safe-url (hermes-dashboard-transport--redact-secret url secrets))
        (url-debug (and (not bootstrap) url-debug))
        (url-automatic-caching (and (not bootstrap) url-automatic-caching))
        (url-max-redirections (if bootstrap 0 url-max-redirections))
        (url-proxy-services (if bootstrap '(("no_proxy" . ".*"))
                              url-proxy-services))
        (url-request-method method)
        (url-request-extra-headers
         (hermes-dashboard-transport--http-explicit-auth-headers headers))
        (url-request-data data)
        (request-timeout (or timeout hermes-dashboard-transport-http-timeout))
        (promise (hermes--promise-make))
        timer request-buffer cancel registered settled)
    (cl-labels
        ((release-owner ()
           (when timer
             (ignore-errors (cancel-timer timer))
             (setq timer nil))
           (when (and registered cancel-setter)
             (setq registered nil)
             (ignore-errors (funcall cancel-setter cancel nil))))
         (reject (reason)
           (unless settled
             (setq settled t)
             (release-owner)
             (hermes-dashboard-transport--close-http-buffer request-buffer)
             (hermes--promise-reject
              promise (if bootstrap "Dashboard token discovery failed" reason)))))
      (setq cancel
            (lambda ()
              (reject "Hermes dashboard request was superseded")))
      (condition-case err
          (progn
            (when cancel-setter
              (unless (funcall cancel-setter cancel-expected cancel)
                (user-error "Hermes dashboard request was superseded"))
              (setq registered t))
            (setq timer
                  (run-at-time
                   request-timeout nil
                   (lambda ()
                     (reject
                      (format "Hermes dashboard request timed out at %s"
                              safe-url)))))
            (setq request-buffer
                  (url-retrieve
                   url
                   (lambda (status)
                     (let ((buffer (current-buffer)))
                       (if settled
                           (hermes-dashboard-transport--close-http-buffer buffer)
                         (setq settled t)
                         (release-owner)
                         (unwind-protect
                             (condition-case response-error
                                 (if bootstrap
                                     (hermes-dashboard-transport--settle-bootstrap-response
                                      promise status buffer bootstrap)
                                   (hermes-dashboard-transport--settle-http-response
                                    promise status buffer safe-url secrets))
                               (error
                                (hermes--promise-reject
                                 promise
                                 (if bootstrap "Dashboard token discovery failed"
                                   (format
                                    "Hermes dashboard response error at %s: %s"
                                    safe-url
                                    (hermes-dashboard-transport--redact-secret
                                     (error-message-string response-error)
                                     secrets))))))
                           (hermes-dashboard-transport--close-http-buffer
                            buffer)))))
                   nil t t))
            (when (and bootstrap (buffer-live-p request-buffer))
              (with-current-buffer request-buffer
                ;; url.el callbacks outlive the dynamic retrieval bindings.
                (setq-local url-max-redirections 0
                            url-automatic-caching nil
                            url-debug nil)))
            (when settled
              (hermes-dashboard-transport--close-http-buffer request-buffer)))
        (error
         (reject (hermes-dashboard-transport--redact-secret
                  (error-message-string err) secrets))))
      promise)))

(defvar hermes-dashboard-transport-http-request-async-function
  #'hermes-dashboard-transport--default-http-request-async
  "Function used for asynchronous remote dashboard HTTP requests.
Called with URL and keyword arguments :method, :headers, :data, and :secrets.
Caller-specific overrides add :timeout, the paired :cancel-setter and
:cancel-expected keywords, or :bootstrap.  Bootstrap requests must disable
redirects/proxies, disk caching and body diagnostics.  Return HTML unparsed for
t, or parsed JSON for `status'.  Return a promise of the response plist.
HTTP failures reject with (hermes-dashboard-http-error MESSAGE STATUS);
plain string rejections never authorize authentication recovery.
Editable config GET responses must retain the raw JSON in `:body-text';
a parsed `:body' alone cannot preserve the types needed for a full-config PUT.")

(cl-defun hermes-dashboard-transport--http-json-async
    (url &key (method "GET") headers body secrets timeout
         cancel-setter cancel-expected)
  "Request URL as JSON asynchronously using METHOD, HEADERS, BODY, and SECRETS.
Return a promise of the response plist.  TIMEOUT overrides the default.
Encode BODY as UTF-8 bytes before handing it to the HTTP executor.
CANCEL-SETTER replaces CANCEL-EXPECTED while this request owns its slot."
  (apply hermes-dashboard-transport-http-request-async-function
         url
         (append
          (list :method method
                :headers (append '(("Accept" . "application/json")) headers)
                ;; Emacs 29 serializes characters; url.el requires bytes.
                :data (and body (encode-coding-string
                                 (json-serialize body :false-object :false
                                                 :null-object :null)
                                 'utf-8 t))
                :secrets secrets)
          (and timeout (list :timeout timeout))
          (and cancel-setter
               (list :cancel-setter cancel-setter
                     :cancel-expected cancel-expected)))))

(defun hermes-dashboard-transport--http-json-request-async
    (request &optional cancel-setter)
  "Send REQUEST, a REST request plist, asynchronously.
Return a promise of the response plist.  CANCEL-SETTER owns cancellation."
  (let ((timeout (plist-get request :timeout)))
    (apply #'hermes-dashboard-transport--http-json-async
           (plist-get request :url)
           (append
            (list :method (plist-get request :method)
                  :headers (plist-get request :headers)
                  :body (plist-get request :body)
                  :secrets (plist-get request :secrets))
            (and timeout (list :timeout timeout))
            (and cancel-setter (list :cancel-setter cancel-setter))))))




;;; Client struct

;; Emacs 29.1 does not wrap the compiler-macro docstrings generated by
;; `cl-defsubst'.  Format only those generated strings, retaining the normal
;; struct layout, accessors and inlining, and all byte-compiler warnings.
(cl-macrolet
    ((cl-defsubst (name args &rest body)
       (let ((form (macroexpand-1 `(cl-defsubst ,name ,args ,@body))))
         (when (eq (car-safe (cadr form)) 'cl-define-compiler-macro)
           (setf (nth 3 (cadr form))
                 (internal--format-docstring-line "%s" (nth 3 (cadr form)))))
         form)))
 (cl-defstruct hermes-dashboard-transport-client
  "State for one dashboard/TUI JSON-RPC WebSocket connection."
  process
  ;; Separate from WebSocket generation: reconnect can keep the same child.
  (process-generation 0)
  websocket
  (host "127.0.0.1")
  port
  token
  base-url
  auth-method
  auth-token
  credential-kind
  credential-reusable-p
  websocket-url
  redacted-websocket-url
  secrets
  ready-p
  ready-promise
  (next-id 0)
  (pending (make-hash-table :test #'equal))
  ;; Server-originated requests have separate correlation and connection scope.
  (server-requests (make-hash-table :test #'equal))
  server-requests-capability
  declines-not-shown-p
  ;; Deprecated: session identity is buffer-local.  These slots are retained
  ;; for incremental source compatibility only; chat and control paths no
  ;; longer read or write them.  Do not add new dependencies on them.
  session-id
  stored-session-id
  (callback #'ignore)
  (subscribers (make-hash-table :test #'eq))
  (session-index (make-hash-table :test #'equal))
  (refcount 0)
  endpoint-key
  idle-timer
  heartbeat-timer
  stopping-p
  reconnecting-p
  (reconnect-attempts 0)
  ;; Bumped by `hermes-dashboard-transport-stop' and manual reconnect so
  ;; scheduled reconnect attempts and ready timeouts armed for an earlier
  ;; connection lifetime become no-ops instead of racing the replacement.
  (generation 0)
  startup-cancel))

(defcustom hermes-dashboard-transport-token-prompt-function #'read-passwd
  "Function used to read an explicit dashboard session token.
Called with one prompt string when loopback discovery cannot read the token
from the dashboard HTML or the local Webapp credential file.  The answer is
validated against the server before it is kept in process memory and saved
to the endpoint's encrypted token store file through Emacs's built-in EPG
support; a rejected token is announced and prompted again."
  :type 'function
  :group 'hermes-dashboard-transport)

(defcustom hermes-dashboard-transport-token-store-directory
  (expand-file-name
   "hermes-emacs/dashboard-tokens"
   (or (let ((xdg (getenv "XDG_CACHE_HOME")))
         (and (stringp xdg)
              (not (string-empty-p (string-trim xdg)))
              (expand-file-name (string-trim xdg))))
       "~/.cache"))
  "Directory holding GPG-encrypted dashboard session tokens.
Defaults to `hermes-emacs/dashboard-tokens' under `XDG_CACHE_HOME' or
`~/.cache'.  Each dashboard endpoint has its own `.gpg' file named after
the endpoint URL and a digest of that URL.  An interactively prompted
token is saved there with Emacs's built-in EPG support and read back on
later sessions, where it is verified against the server before use,
instead of prompting again."
  :type 'directory
  :group 'hermes-dashboard-transport)

(defcustom hermes-dashboard-transport-token-gpg-recipient nil
  "GPG key used to encrypt stored dashboard session tokens.
A key ID, fingerprint, or user ID passed to `epg-list-keys'.  When nil,
every encrypt-capable secret key in the local GnuPG keyring is used."
  :type '(choice (const :tag "All secret keys" nil)
                 (string :tag "GPG key ID or user ID"))
  :group 'hermes-dashboard-transport)

(defcustom hermes-dashboard-transport-remote-auth-method 'auto
  "Authentication method for remote dashboard attach.
`auto' probes /api/status.  An ungated dashboard uses a legacy session token.
Without explicit credentials, 127.0.0.1 endpoints discover the token
asynchronously from the dashboard HTML, or from the private
`webapp/session-token' file for a Hermes 1.x Webapp page that withholds the
token from its HTML.  The credential file is looked up under the `hermes_home'
reported by `/api/status', then `HERMES_HOME' and the default `~/.hermes'.
Discovery never follows redirects.
A gated dashboard prefers stored basic credentials when a basic provider is
available, then RFC 8252 native PKCE when `/api/status' advertises
`native_pkce', and otherwise attempts basic login.  `token' forces the legacy
/api/ws?token= path.  `basic' forces username/password login and a single-use
WebSocket ticket.  `native' forces the cookieless native PKCE attach path."
  :type '(choice (const :tag "Auto" auto)
                 (const :tag "Legacy session token" token)
                 (const :tag "Basic/password gated auth" basic)
                 (const :tag "Native PKCE OAuth" native))
  :group 'hermes-dashboard-transport)

(defcustom hermes-dashboard-transport-native-login-timeout 300
  "Seconds to wait for the system-browser native PKCE loopback callback."
  :type 'number
  :group 'hermes-dashboard-transport)

(defconst hermes-dashboard-transport--native-auth-user
  "hermes-dashboard-native"
  "Auth-source login used for native dashboard OAuth tokens.")

(defconst hermes-dashboard-transport--native-auth-port
  "hermes-dashboard-native"
  "Auth-source port used for native dashboard OAuth tokens.")

(defconst hermes-dashboard-transport--native-done-html
  (concat
   "<!doctype html><meta charset=\"utf-8\"><title>Signed in</title>"
   "<body style=\"font:15px system-ui;margin:3rem;text-align:center\">"
   "<h2>Signed in to Hermes</h2>"
   "<p>You can close this window and return to Emacs.</p>")
  "HTML served on the native PKCE loopback after the browser returns.")

(defvar hermes-dashboard-transport-browse-url-function #'browse-url
  "Function used to open the native PKCE authorize URL.
Called with one URL string argument.")

(defun hermes-dashboard-transport--browse-url (url)
  "Open URL with `hermes-dashboard-transport-browse-url-function'."
  (funcall hermes-dashboard-transport-browse-url-function url))

(defun hermes-dashboard-transport--random-bytes (n)
  "Return N cryptographically strong random bytes.
Linux Emacs cannot seek `/dev/urandom`, so this prefers `openssl rand` and
falls back to `head -c` from `/dev/urandom`.  Never uses Emacs `random`."
  (unless (and (integerp n) (> n 0))
    (error "Random byte count must be a positive integer"))
  (let ((bytes
         (or (hermes-dashboard-transport--random-bytes-command
              n "openssl" nil "rand" (number-to-string n))
             (hermes-dashboard-transport--random-bytes-command
              n "head" "/dev/urandom" "-c" (number-to-string n)))))
    (unless (and (stringp bytes) (= (length bytes) n))
      (error "Failed to read %d cryptographically strong random bytes" n))
    bytes))

(defun hermes-dashboard-transport--random-bytes-command
    (n program infile &rest args)
  "Return N bytes from PROGRAM with ARGS, or nil on failure.
INFILE is the optional stdin file for PROGRAM."
  (when (executable-find program)
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (let* ((coding-system-for-read 'binary)
             (coding-system-for-write 'binary)
             (status (apply #'call-process program infile t nil args)))
        (and (eq status 0)
             (= (buffer-size) n)
             (buffer-string))))))

(defun hermes-dashboard-transport--base64url-no-pad (raw)
  "Return base64url encoding of RAW without padding."
  (let ((encoded (base64-encode-string raw t)))
    (setq encoded (replace-regexp-in-string "\\+" "-" encoded t t))
    (setq encoded (replace-regexp-in-string "/" "_" encoded t t))
    (replace-regexp-in-string "=+\\'" "" encoded t t)))

(defun hermes-dashboard-transport--pkce-pair ()
  "Return a native PKCE plist with :verifier, :challenge, and :method."
  (let* ((verifier (hermes-dashboard-transport--base64url-no-pad
                    (hermes-dashboard-transport--random-bytes 32)))
         (challenge (hermes-dashboard-transport--base64url-no-pad
                     (secure-hash 'sha256 verifier nil nil t))))
    (list :verifier verifier :challenge challenge :method "S256")))

(defun hermes-dashboard-transport--native-state ()
  "Return a high-entropy CSRF state for native PKCE."
  (hermes-dashboard-transport--base64url-no-pad
   (hermes-dashboard-transport--random-bytes 24)))

(defun hermes-dashboard-transport--status-auth-flows (status)
  "Return auth flow names from STATUS as strings."
  (mapcar #'hermes-transport--scalar-string
          (or (hermes-transport--get status 'auth_flows) '())))

(defun hermes-dashboard-transport--status-supports-native-pkce-p (status)
  "Return non-nil when STATUS advertises the native_pkce auth flow."
  (member "native_pkce"
          (hermes-dashboard-transport--status-auth-flows status)))

(defun hermes-dashboard-transport--status-oauth-provider (status)
  "Return the first non-basic auth provider name from STATUS, or nil."
  (cl-find-if (lambda (name)
                (and (stringp name)
                     (not (string-empty-p name))
                     (not (equal name "basic"))))
              (hermes-dashboard-transport--status-auth-providers status)))

(defun hermes-dashboard-transport--native-token-plist (body &optional previous)
  "Return a native token plist parsed from JSON BODY, or nil.
When BODY omits refresh_token, keep PREVIOUS's refresh token if present."
  (let ((access (hermes-transport--scalar-string
                 (hermes-transport--get body 'access_token)))
        (refresh (hermes-transport--scalar-string
                  (hermes-transport--get body 'refresh_token)))
        (expires (hermes-transport--get body 'expires_at))
        (provider (or (hermes-transport--scalar-string
                       (hermes-transport--get body 'provider))
                      (plist-get previous :provider)
                      ""))
        (user-id (or (hermes-transport--scalar-string
                      (hermes-transport--get body 'user_id))
                     (plist-get previous :user-id)
                     ""))
        (prior-refresh (plist-get previous :refresh-token)))
    (when (and access (not (string-empty-p access)))
      (list :access-token access
            :refresh-token (if (and (stringp refresh)
                                    (not (string-empty-p refresh)))
                               refresh
                             (or prior-refresh ""))
            :expires-at (if (numberp expires) expires 0)
            :provider provider
            :user-id user-id))))

(defconst hermes-dashboard-transport--native-token-prefix "base64:"
  "Prefix for netrc-safe native token secrets.")

(defun hermes-dashboard-transport--native-token-encode (tokens)
  "Return the auth-source secret string for TOKENS."
  (concat
   hermes-dashboard-transport--native-token-prefix
   (base64-encode-string
    (json-serialize
     `((access_token . ,(plist-get tokens :access-token))
       (refresh_token . ,(plist-get tokens :refresh-token))
       (expires_at . ,(or (plist-get tokens :expires-at) 0))
       (provider . ,(or (plist-get tokens :provider) ""))
       (user_id . ,(or (plist-get tokens :user-id) ""))))
    t)))

(defun hermes-dashboard-transport--native-token-decode (secret)
  "Return a native token plist decoded from SECRET, or nil.
Legacy unencoded JSON secrets remain readable."
  (when (and (stringp secret) (not (string-empty-p secret)))
    (condition-case nil
        (let ((json
               (if (string-prefix-p
                    hermes-dashboard-transport--native-token-prefix secret)
                   (base64-decode-string
                    (substring
                     secret
                     (length hermes-dashboard-transport--native-token-prefix)))
                 secret)))
          (hermes-dashboard-transport--native-token-plist
           (hermes-transport-json-parse json)))
      (error nil))))

(defvar hermes-dashboard-transport--native-token-memory
  (make-hash-table :test #'equal)
  "Process-local native token cache keyed by normalized base URL.")

(defvar hermes-dashboard-transport--native-token-store-active nil
  "Base URL keys being persisted in the current dynamic call stack.")

(defun hermes-dashboard-transport--native-owner-current-p (owner-current-p)
  "Return non-nil when optional OWNER-CURRENT-P still owns native auth."
  (or (null owner-current-p)
      (and (functionp owner-current-p)
           (condition-case nil
               (funcall owner-current-p)
             ((error quit) nil)))))

(defun hermes-dashboard-transport--native-token-memory-key (base-url)
  "Return the memory-cache key for BASE-URL."
  (or (hermes-dashboard-transport--normalize-base-url base-url) base-url))

(defun hermes-dashboard-transport--native-token-netrc-files ()
  "Return file-backed netrc/authinfo sources configured in `auth-sources'."
  (delq nil
        (mapcar
         (lambda (source)
           (condition-case nil
               (let ((backend (auth-source-backend-parse source)))
                 (when (and backend
                            (eq (slot-value backend 'type) 'netrc))
                   (let ((file (slot-value backend 'source)))
                     (and (stringp file) (expand-file-name file)))))
             (error nil)))
         auth-sources)))

(defun hermes-dashboard-transport--native-token-netrc-line-entry (line file)
  "Return the auth-source entry represented by netrc LINE from FILE."
  (condition-case nil
      (with-temp-buffer
        (insert line "\n")
        (goto-char (point-min))
        (car (auth-source-netrc-normalize
              (auth-source-netrc-parse-entries (lambda (_entry) t) 1)
              file)))
    (error nil)))

(defun hermes-dashboard-transport--native-token-netrc-entry-p (entry hosts)
  "Return non-nil when ENTRY is this client's native token for HOSTS."
  (and (member (plist-get entry :host) hosts)
       (equal (plist-get entry :user)
              hermes-dashboard-transport--native-auth-user)
       (equal (plist-get entry :port)
              hermes-dashboard-transport--native-auth-port)))

(defun hermes-dashboard-transport--native-token-delete-netrc-file (file hosts)
  "Delete this client's one-line native token entries for HOSTS from FILE."
  (when (file-readable-p file)
    (with-temp-buffer
      (insert-file-contents file)
      (let ((changed nil))
        (goto-char (point-min))
        (while (not (eobp))
          (let* ((start (point))
                 (end (line-beginning-position 2))
                 (entry
                  (hermes-dashboard-transport--native-token-netrc-line-entry
                   (buffer-substring-no-properties start end) file)))
            (if (hermes-dashboard-transport--native-token-netrc-entry-p
                 entry hosts)
                (progn
                  (delete-region start end)
                  (setq changed t))
              (goto-char end))))
        (when changed
          (when auth-source-gpg-encrypt-to
            (make-local-variable 'epa-file-encrypt-to)
            (when (listp auth-source-gpg-encrypt-to)
              (setq epa-file-encrypt-to auth-source-gpg-encrypt-to)))
          (write-region (point-min) (point-max) file nil 'silent))))))

(defun hermes-dashboard-transport--native-token-delete-disk (base-url)
  "Delete auth-source native token entries for BASE-URL."
  (let ((hosts (hermes-dashboard-transport--auth-source-hosts base-url)))
    (when (fboundp 'auth-source-forget-all-cached)
      (auth-source-forget-all-cached))
    (dolist (host hosts)
      (ignore-errors
        (auth-source-delete
         :host host
         :user hermes-dashboard-transport--native-auth-user
         :port hermes-dashboard-transport--native-auth-port)))
    ;; The netrc backend documents that `auth-source-delete' is search-only.
    ;; Remove the one-line records produced by its own save function directly.
    (dolist (file (hermes-dashboard-transport--native-token-netrc-files))
      (ignore-errors
        (hermes-dashboard-transport--native-token-delete-netrc-file
         file hosts))))
  (when (fboundp 'auth-source-forget-all-cached)
    (auth-source-forget-all-cached)))

(defun hermes-dashboard-transport--native-token-write-disk (base-url tokens)
  "Write TOKENS for BASE-URL to auth-source and return non-nil on success."
  (when (fboundp 'auth-source-forget-all-cached)
    (auth-source-forget-all-cached))
  (let* ((secret (hermes-dashboard-transport--native-token-encode tokens))
         (auth-source-creation-defaults
          `((user . ,hermes-dashboard-transport--native-auth-user)
            (port . ,hermes-dashboard-transport--native-auth-port)
            (secret . ,secret)))
         (host (car (hermes-dashboard-transport--auth-source-hosts base-url)))
         (entry (car (and host
                          (auth-source-search
                           :host host
                           :user hermes-dashboard-transport--native-auth-user
                           :port hermes-dashboard-transport--native-auth-port
                           :max 1
                           :create t
                           :require '(:secret))))))
    (when-let* ((save (and entry (plist-get entry :save-function))))
      (funcall save))
    (when (fboundp 'auth-source-forget-all-cached)
      (auth-source-forget-all-cached))
    (let ((loaded (hermes-dashboard-transport--native-token-load-disk base-url))
          (expected (hermes-dashboard-transport--native-token-decode
                     (hermes-dashboard-transport--native-token-encode tokens))))
      (equal loaded expected))))

(defun hermes-dashboard-transport--native-token-load-disk (base-url)
  "Return native tokens for BASE-URL from auth-source only, or nil."
  (when-let* ((entry (hermes-dashboard-transport--auth-source-entry
                      base-url
                      :user hermes-dashboard-transport--native-auth-user
                      :port hermes-dashboard-transport--native-auth-port
                      :require '(:secret)))
              (secret (hermes-dashboard-transport--auth-source-secret entry)))
    (hermes-dashboard-transport--native-token-decode secret)))

(defun hermes-dashboard-transport--native-token-load (base-url)
  "Return stored native tokens for BASE-URL, or nil."
  (let ((key (hermes-dashboard-transport--native-token-memory-key base-url)))
    (or (gethash key hermes-dashboard-transport--native-token-memory)
        (when-let* ((disk (hermes-dashboard-transport--native-token-load-disk
                           base-url)))
          (puthash key disk hermes-dashboard-transport--native-token-memory)
          disk))))

(defun hermes-dashboard-transport--native-token-restore
    (base-url key prior-memory-present prior-memory prior-disk)
  "Restore native state for BASE-URL and memory KEY.
PRIOR-MEMORY-PRESENT distinguishes PRIOR-MEMORY from an absent cache entry.
PRIOR-DISK is the exact durable token value to restore."
  (if prior-memory-present
      (puthash key prior-memory hermes-dashboard-transport--native-token-memory)
    (remhash key hermes-dashboard-transport--native-token-memory))
  (condition-case nil
      (let ((auth-source-save-behavior t)
            (auth-source-netrc-cache nil))
        (when (fboundp 'auth-source-forget-all-cached)
          (auth-source-forget-all-cached))
        (if prior-disk
            (progn
              (hermes-dashboard-transport--native-token-delete-disk base-url)
              (unless (hermes-dashboard-transport--native-token-write-disk
                       base-url prior-disk)
                (error "Native token rollback verification failed")))
          (hermes-dashboard-transport--native-token-delete-disk base-url)
          (when (hermes-dashboard-transport--native-token-load-disk base-url)
            (error "Native token rollback deletion failed")))
        t)
    ((error quit)
     ;; Fail closed: make one last best-effort removal of stale new credentials.
     (condition-case nil
         (hermes-dashboard-transport--native-token-delete-disk base-url)
       ((error quit) nil))
     nil)))

(defun hermes-dashboard-transport--native-token-store
    (base-url tokens &optional owner-current-p)
  "Persist TOKENS for BASE-URL while OWNER-CURRENT-P owns the effect.
Delete the stored entry when TOKENS is nil.  Failed or stale writes restore the
exact previous memory presence/value and durable token value."
  (hermes-dashboard-transport--require-auth-source)
  (unless (hermes-dashboard-transport--native-owner-current-p owner-current-p)
    (user-error "Native dashboard sign-in was superseded"))
  (let ((key (hermes-dashboard-transport--native-token-memory-key base-url)))
    (when (member key hermes-dashboard-transport--native-token-store-active)
      (user-error "Native token persistence is already in progress"))
    (let ((hermes-dashboard-transport--native-token-store-active
           (cons key hermes-dashboard-transport--native-token-store-active)))
      (let* ((missing (make-symbol "missing"))
             (prior-memory
              (gethash key hermes-dashboard-transport--native-token-memory missing))
             (prior-memory-present (not (eq prior-memory missing)))
             (prior-disk
              (hermes-dashboard-transport--native-token-load-disk base-url)))
        (unless (hermes-dashboard-transport--native-owner-current-p owner-current-p)
          (user-error "Native dashboard sign-in was superseded"))
        (condition-case err
            (progn
              (if tokens
                  (puthash key tokens
                           hermes-dashboard-transport--native-token-memory)
                (remhash key hermes-dashboard-transport--native-token-memory))
              (hermes-dashboard-transport--native-token-delete-disk base-url)
              (when (and tokens
                         (not (hermes-dashboard-transport--native-token-write-disk
                               base-url tokens)))
                (error "Native token store verification failed"))
              (unless (hermes-dashboard-transport--native-owner-current-p
                       owner-current-p)
                (user-error "Native dashboard sign-in was superseded"))
              tokens)
          ((error quit)
           (unless (hermes-dashboard-transport--native-token-restore
                    base-url key prior-memory-present prior-memory prior-disk)
             (user-error
              "Native token persistence failed and durable rollback failed"))
           (signal (car err) (cdr err))))))))

(defun hermes-dashboard-transport--native-token-needs-refresh-p
    (tokens &optional now skew)
  "Return non-nil when TOKENS should be refreshed.
NOW defaults to the current unix time; SKEW defaults to 60 seconds."
  (let* ((expires (plist-get tokens :expires-at))
         (now (or now (time-convert nil 'integer)))
         (skew (or skew 60)))
    (or (not (numberp expires))
        (<= expires 0)
        (>= now (- expires skew)))))

(defun hermes-dashboard-transport--native-authorize-url
    (base-url challenge redirect-uri state &optional provider)
  "Return the native authorize URL for BASE-URL.
CHALLENGE, REDIRECT-URI, STATE, and optional PROVIDER become query parameters."
  (let ((query `((code_challenge . ,challenge)
                 (code_challenge_method . "S256")
                 (redirect_uri . ,redirect-uri)
                 (state . ,state))))
    (when (and (stringp provider) (not (string-empty-p provider)))
      (push (cons 'provider provider) query))
    (concat (hermes-dashboard-transport--api-url
             base-url "/auth/native/authorize")
            (hermes-dashboard-transport--query-string (nreverse query)))))

(defun hermes-dashboard-transport--query-alist (query)
  "Return QUERY string as an alist of decoded (KEY . VALUE) pairs.
Signals when any key appears more than once."
  (let ((params (url-parse-query-string (or query "") nil t))
        (seen (make-hash-table :test #'equal))
        out)
    (dolist (pair params)
      (let ((key (car pair))
            (values (cdr pair)))
        (when (or (gethash key seen)
                  (/= (length values) 1))
          (user-error "Loopback callback has duplicate or empty parameters"))
        (puthash key t seen)
        (push (cons key (car values)) out)))
    (nreverse out)))

(defun hermes-dashboard-transport--native-loopback-query (request authority)
  "Return REQUEST's literal callback query after validating AUTHORITY.
Require origin-form GET /callback and exactly one Host for the listener."
  (let* ((case-fold-search nil)
         (lines (split-string request "\r\n"))
         (line (car lines))
         (query (and (string-match
                      "\\`GET /callback[?]\\([^ #\r\n]+\\) HTTP/1\\.[01]\\'" line)
                     (match-string 1 line)))
         hosts)
    (unless (and query (string-suffix-p "\r\n\r\n" request))
      (user-error "Loopback callback is not a GET /callback request"))
    (dolist (header (butlast (cdr lines) 2))
      (unless (string-match
               "\\`\\([!#$%&'*+.^_`|~a-zA-Z0-9-]+\\):[ \t]*\\([^\r\n]*\\)\\'"
               header)
        (user-error "Loopback callback has malformed headers"))
      (when (equal (downcase (match-string 1 header)) "host")
        (push (string-trim (match-string 2 header)) hosts)))
    (unless (and (stringp authority) (equal hosts (list authority)))
      (user-error "Loopback callback authority mismatch"))
    query))

(defun hermes-dashboard-transport--native-parse-loopback
    (request expected-state authority)
  "Parse loopback REQUEST for EXPECTED-STATE and listener AUTHORITY.
Return (:code CODE) only after validating the exact target, Host and state."
  (let* ((query (hermes-dashboard-transport--native-loopback-query
                 request authority))
         (params (hermes-dashboard-transport--query-alist query))
         (error (cdr (assoc "error" params)))
         (code (cdr (assoc "code" params)))
         (state (cdr (assoc "state" params))))
    (unless (and (stringp expected-state)
                 (stringp state)
                 (equal state expected-state))
      (user-error "Loopback callback state mismatch (possible CSRF)"))
    (when error
      (user-error "Gateway rejected native login"))
    (unless (and (stringp code) (not (string-empty-p code)))
      (user-error "Loopback callback missing authorization code"))
    (list :code code)))

(defun hermes-dashboard-transport--native-loopback-reply (process &optional ok)
  "Write a completion page to PROCESS and close it.
OK non-nil means the callback was accepted."
  (when (process-live-p process)
    (let* ((body (if ok
                     hermes-dashboard-transport--native-done-html
                   "<!doctype html><title>Hermes</title><p>Sign-in could not be completed.</p>"))
           (payload
            (concat "HTTP/1.1 "
                    (if ok "200 OK" "400 Bad Request")
                    "\r\n"
                    "Content-Type: text/html; charset=utf-8\r\n"
                    "Connection: close\r\n"
                    "Content-Length: "
                    (number-to-string (string-bytes body))
                    "\r\n\r\n"
                    body)))
      (ignore-errors (process-send-string process payload))
      (ignore-errors (delete-process process)))))

(defconst hermes-dashboard-transport--native-loopback-max-bytes 16384
  "Maximum accepted bytes for one native loopback HTTP request.")

(defun hermes-dashboard-transport--native-loopback-listen (on-request)
  "Start a loopback HTTP listener and call ON-REQUEST with the first request.
ON-REQUEST receives (REQUEST CLIENT).  Return a plist with :process, :port,
:redirect-uri, and :children."
  (let* ((children nil)
         (acc (make-hash-table :test #'eq))
         process
         port
         (closed nil)
         (deliver
          (lambda (request client)
            (unless closed
              (setq closed t)
              (funcall on-request request client)))))
    (setq process
          (make-network-process
           :name "hermes-native-loopback"
           :buffer nil
           :host "127.0.0.1"
           :service t
           :server t
           :noquery t
           :coding 'binary
           :log
           (lambda (_server client _message)
             (push client children)
             (set-process-query-on-exit-flag client nil))
           :filter
           (lambda (client chunk)
             (unless (processp client)
               (setq client process))
             (let* ((prev (or (gethash client acc) ""))
                    (next (concat prev (if (stringp chunk) chunk ""))))
               (cond
                ((> (length next)
                    hermes-dashboard-transport--native-loopback-max-bytes)
                 (remhash client acc)
                 (hermes-dashboard-transport--native-loopback-reply client nil))
                ((string-match "\r?\n\r?\n" next)
                 (remhash client acc)
                 (funcall deliver (substring next 0 (match-end 0)) client))
                (t
                 (puthash client next acc)))))
           :sentinel
           (lambda (proc _event)
             (when (memq (process-status proc) '(closed failed exit signal))
               (setq children (delq proc children))
               (remhash proc acc)))))
    (unless (process-live-p process)
      (user-error "Failed to bind loopback listener for native login"))
    (setq port
          (or (process-contact process :service)
              (car (last (process-contact process :local)))))
    (unless (integerp port)
      (delete-process process)
      (user-error "Failed to determine native loopback port"))
    (list :process process
          :port port
          :children (lambda () children)
          :redirect-uri (format "http://127.0.0.1:%d/callback" port))))

(defun hermes-dashboard-transport--native-loopback-close (server)
  "Close SERVER listener and any accepted child connections."
  (when server
    (dolist (child (ignore-errors
                     (and (functionp (plist-get server :children))
                          (funcall (plist-get server :children)))))
      (when (ignore-errors (process-live-p child))
        (ignore-errors (delete-process child))))
    (when-let* ((proc (plist-get server :process)))
      (when (ignore-errors (process-live-p proc))
        (ignore-errors (delete-process proc))))))

(defun hermes-dashboard-transport--native-login-response
    (response owner-current-p finish fail)
  "Validate token RESPONSE under OWNER-CURRENT-P and call FINISH or FAIL."
  (if (not (hermes-dashboard-transport--native-owner-current-p owner-current-p))
      (funcall fail "Native dashboard sign-in was superseded")
    (condition-case err
        (if-let* ((tokens (hermes-dashboard-transport--native-token-plist
                          (plist-get response :body))))
            (funcall finish tokens)
          (funcall fail "Gateway token response missing access_token"))
      (error (funcall fail (error-message-string err))))))

(defun hermes-dashboard-transport--native-login-exchange
    (base-url code verifier cancel-setter cancel owner-current-p finish fail)
  "Redeem CODE at BASE-URL using VERIFIER asynchronously.
CANCEL-SETTER transfers CANCEL to HTTP ownership.  OWNER-CURRENT-P guards
adoption; FINISH and FAIL settle the original login lifetime."
  (hermes--promise-then
   (hermes-dashboard-transport--http-json-async
    (hermes-dashboard-transport--api-url base-url "/auth/native/token")
    :method "POST"
    :headers '(("Content-Type" . "application/json"))
    :body `((code . ,code) (code_verifier . ,verifier))
    :secrets (list code verifier)
    :cancel-setter cancel-setter :cancel-expected cancel)
   (lambda (response)
     (hermes-dashboard-transport--native-login-response
      response owner-current-p finish fail))
   fail))

(defun hermes-dashboard-transport--native-login-callback
    (request client state authority owner-current-p accept fail)
  "Validate REQUEST from CLIENT against STATE, AUTHORITY and OWNER-CURRENT-P.
Call ACCEPT with the code after validation, or FAIL with a safe diagnostic."
  (condition-case err
      (progn
        (unless (hermes-dashboard-transport--native-owner-current-p owner-current-p)
          (user-error "Native dashboard sign-in was superseded"))
        (let ((parsed (hermes-dashboard-transport--native-parse-loopback
                       request state authority)))
          (hermes-dashboard-transport--native-loopback-reply client t)
          (funcall accept (plist-get parsed :code))))
    (error
     (hermes-dashboard-transport--native-loopback-reply client nil)
     (funcall fail (error-message-string err)))))

(defun hermes-dashboard-transport--native-login-async
    (base-url &optional provider startup-cancel-setter owner-current-p)
  "Return a promise of native tokens for BASE-URL after browser PKCE login.
Optional PROVIDER is forwarded to the authorize URL when non-empty.
STARTUP-CANCEL-SETTER registers the exact login cancellation owner when non-nil.
OWNER-CURRENT-P guards callback effects when non-nil."
  (let* ((promise (hermes--promise-make))
         (pkce (hermes-dashboard-transport--pkce-pair))
         (state (hermes-dashboard-transport--native-state))
         (settled nil)
         (server nil)
         (timer nil)
         (cancel nil)
         (cancel-registered nil)
         (cleanup
          (lambda ()
            (let ((owned-timer timer)
                  (owned-server server)
                  (registered cancel-registered))
              (setq timer nil server nil cancel-registered nil)
              (when owned-timer
                (ignore-errors (cancel-timer owned-timer)))
              (ignore-errors
                (hermes-dashboard-transport--native-loopback-close owned-server))
              (when (and registered startup-cancel-setter cancel)
                (ignore-errors
                  (funcall startup-cancel-setter cancel nil))))))
         (fail
          (lambda (reason)
            (unless settled
              (setq settled t)
              (funcall cleanup)
              (hermes--promise-reject promise reason))))
         (finish
          (lambda (tokens)
            (unless settled
              (setq settled t)
              (funcall cleanup)
              (hermes--promise-resolve promise tokens)))))
    (setq cancel
          (lambda ()
            (funcall fail "Native dashboard sign-in was superseded")))
    (if (not (hermes-dashboard-transport--native-owner-current-p
              owner-current-p))
        (funcall fail "Native dashboard sign-in was superseded")
      (condition-case err
          (progn
            (when startup-cancel-setter
              (unless (funcall startup-cancel-setter nil cancel)
                (user-error "Native dashboard sign-in was superseded"))
              (setq cancel-registered t))
            (setq server
                  (hermes-dashboard-transport--native-loopback-listen
                   (lambda (request client)
                     (unless settled
                       (hermes-dashboard-transport--native-login-callback
                        request client state
                        (format "127.0.0.1:%d" (plist-get server :port))
                        owner-current-p
                        (lambda (code)
                          ;; Close the listener before starting the exchange.
                          (hermes-dashboard-transport--native-loopback-close server)
                          (setq server nil)
                          (hermes-dashboard-transport--native-login-exchange
                           base-url code (plist-get pkce :verifier)
                           startup-cancel-setter cancel owner-current-p finish fail))
                        fail)))))
            (setq timer
                  (run-at-time
                   hermes-dashboard-transport-native-login-timeout
                   nil
                   (lambda ()
                     (funcall fail
                              "Native sign-in timed out before the browser returned"))))
            (hermes-dashboard-transport--browse-url
             (hermes-dashboard-transport--native-authorize-url
              base-url
              (plist-get pkce :challenge)
              (plist-get server :redirect-uri)
              state
              provider)))
        (error (funcall fail (error-message-string err)))))
    promise))

(defun hermes-dashboard-transport--native-ticket-auth
    (host port base-url tokens ticket-response)
  "Return ticket WebSocket auth from TOKENS and TICKET-RESPONSE.
HOST, PORT, and BASE-URL build the authenticated WebSocket URL."
  (let ((ticket (hermes-transport--scalar-string
                 (hermes-transport--get (plist-get ticket-response :body)
                                        'ticket)))
        (access (plist-get tokens :access-token))
        (refresh (plist-get tokens :refresh-token)))
    (unless (and ticket (not (string-empty-p ticket)))
      (user-error "Hermes dashboard did not return a WebSocket ticket"))
    (list :url (hermes-dashboard-transport--websocket-url
                host port ticket base-url "ticket")
          :redacted-url (hermes-dashboard-transport--redacted-websocket-url
                         host port base-url "ticket")
          :kind 'ticket :reusable-p nil
          :secrets (delq nil (list access refresh ticket)))))

(defun hermes-dashboard-transport--native-ticket-async
    (host port base-url tokens &optional cancel-setter owner-current-p)
  "Return a promise of ticket WebSocket auth using native TOKENS.
HOST, PORT, and BASE-URL build the authenticated WebSocket URL.
CANCEL-SETTER owns the request.  OWNER-CURRENT-P guards its effects."
  (if (not (hermes-dashboard-transport--native-owner-current-p owner-current-p))
      (hermes--promise-rejected "Native dashboard sign-in was superseded")
    (let* ((access (plist-get tokens :access-token))
           (refresh (plist-get tokens :refresh-token))
           (secrets (delq nil (list access refresh))))
      (hermes--promise-then
       (hermes-dashboard-transport--http-json-async
        (hermes-dashboard-transport--api-url base-url "/api/auth/ws-ticket")
        :method "POST"
        :headers `(("Authorization" . ,(concat "Bearer " access)))
        :secrets secrets
        :cancel-setter cancel-setter)
       (lambda (ticket-response)
         (if (hermes-dashboard-transport--native-owner-current-p owner-current-p)
             (hermes-dashboard-transport--native-ticket-auth
              host port base-url tokens ticket-response)
           (hermes--promise-rejected
            "Native dashboard sign-in was superseded")))
       (lambda (reason)
         (hermes--promise-rejected reason))))))

(defun hermes-dashboard-transport--native-store-owned-tokens
    (base-url tokens owner-current-p)
  "Store TOKENS for BASE-URL while OWNER-CURRENT-P owns native auth."
  (unless (hermes-dashboard-transport--native-owner-current-p owner-current-p)
    (user-error "Native dashboard sign-in was superseded"))
  (if owner-current-p
      (hermes-dashboard-transport--native-token-store
       base-url tokens owner-current-p)
    (hermes-dashboard-transport--native-token-store base-url tokens))
  tokens)

(defun hermes-dashboard-transport--native-login-and-store-async
    (base-url provider cancel-setter owner-current-p)
  "Return login tokens stored for BASE-URL under OWNER-CURRENT-P.
PROVIDER selects OAuth; CANCEL-SETTER owns startup work."
  (hermes--promise-map
   (hermes-dashboard-transport--native-login-async
    base-url provider cancel-setter owner-current-p)
   (lambda (tokens)
     (hermes-dashboard-transport--native-store-owned-tokens
      base-url tokens owner-current-p))))

(defvar hermes-dashboard-transport--native-refreshes
  (make-hash-table :test #'equal)
  "Pending native refresh operations keyed by endpoint.")

(defun hermes-dashboard-transport--native-refresh-current-p (operation)
  "Return non-nil when OPERATION has a current consumer."
  (seq-some #'funcall (plist-get operation :waiters)))

(defun hermes-dashboard-transport--native-refresh-wait
    (base-url operation cancel-setter owner-current-p)
  "Join OPERATION for BASE-URL under CANCEL-SETTER and OWNER-CURRENT-P.
Cancelling one waiter leaves the exchange available to other consumers."
  (let ((promise (hermes--promise-make)) (active t) cancel)
    (let ((current-p
           (lambda ()
             (and active
                  (hermes-dashboard-transport--native-owner-current-p
                   owner-current-p)))))
      (push current-p (plist-get operation :waiters))
      (setq cancel
            (lambda ()
              (setq active nil)
              (hermes--promise-reject
               promise "Native dashboard sign-in was superseded")
              (unless (hermes-dashboard-transport--native-refresh-current-p
                       operation)
                (when-let* ((abort (plist-get operation :cancel)))
                  (funcall abort)))))
      (condition-case err
          (when (and cancel-setter
                     (not (funcall cancel-setter nil cancel)))
            (funcall cancel))
        ((error quit)
         (funcall cancel)
         (hermes--promise-reject promise (error-message-string err))))
      (hermes--promise-then
       (plist-get operation :promise)
       (lambda (tokens)
         (if (and (funcall current-p)
                  (eq tokens (hermes-dashboard-transport--native-token-load
                              base-url)))
             (hermes--promise-resolve promise tokens)
           (funcall cancel)))
       (lambda (reason) (hermes--promise-reject promise reason)))
      (hermes--promise-finally
       promise
       (lambda ()
         (setq active nil)
         (when cancel-setter
           (funcall cancel-setter cancel nil)))))))

(defun hermes-dashboard-transport--native-refresh-accept
    (base-url old-tokens current-p response)
  "Accept RESPONSE tokens for BASE-URL while OLD-TOKENS remain current.
CURRENT-P must still own the refresh operation and its persistence."
  ;; Token identity fences a newer login or rotation.  During the
  ;; store's own memory replacement its existing owner guard applies.
  (unless (and (funcall current-p)
               (eq old-tokens
                   (hermes-dashboard-transport--native-token-load base-url)))
    (error "Native dashboard sign-in was superseded"))
  (if-let* ((next (hermes-dashboard-transport--native-token-plist
                  (plist-get response :body) old-tokens)))
      (hermes-dashboard-transport--native-store-owned-tokens
       base-url next current-p)
    (error "Gateway refresh response missing access_token")))

(defun hermes-dashboard-transport--native-refresh-start
    (base-url tokens operation)
  "Start the shared refresh OPERATION for BASE-URL and TOKENS."
  (let* ((key (hermes-dashboard-transport--native-token-memory-key base-url))
         (current-p
          (lambda ()
            (and (eq operation
                     (gethash key hermes-dashboard-transport--native-refreshes))
                 (hermes-dashboard-transport--native-refresh-current-p
                  operation))))
         (request
          (hermes--promise-then
           (hermes-dashboard-transport--http-json-async
            (hermes-dashboard-transport--api-url base-url "/auth/native/refresh")
            :method "POST" :headers '(("Content-Type" . "application/json"))
            :body (append
                   `((refresh_token . ,(plist-get tokens :refresh-token)))
                   (when-let* ((provider (hermes-transport--non-empty-string
                                         (plist-get tokens :provider))))
                     `((provider . ,provider))))
            :secrets (list (plist-get tokens :refresh-token))
            :cancel-setter
            (lambda (expected next)
              (when (eq expected (plist-get operation :cancel))
                (setf (plist-get operation :cancel) next)
                t)))
           (lambda (response)
             (hermes-dashboard-transport--native-refresh-accept
              base-url tokens current-p response)))))
    (hermes--promise-then
     (hermes--promise-finally
      request
      (lambda ()
        (when (eq operation
                  (gethash key hermes-dashboard-transport--native-refreshes))
          (remhash key hermes-dashboard-transport--native-refreshes))))
     (lambda (next)
       (hermes--promise-resolve (plist-get operation :promise) next))
     (lambda (reason)
       (hermes--promise-reject (plist-get operation :promise) reason)))))

(defun hermes-dashboard-transport--native-refresh-async
    (base-url tokens &optional cancel-setter owner-current-p)
  "Return refreshed native TOKENS for BASE-URL as a promise.
Coalesce consumers of the same credential generation.  CANCEL-SETTER owns
only this waiter; OWNER-CURRENT-P guards its persistence and delivery."
  (cond
   ((not (hermes-dashboard-transport--native-owner-current-p owner-current-p))
    (hermes--promise-rejected "Native dashboard sign-in was superseded"))
   ((not (hermes-transport--non-empty-string (plist-get tokens :refresh-token)))
    (hermes--promise-rejected
     "Native dashboard tokens expired and no refresh token is stored"))
   (t
    (let* ((key (hermes-dashboard-transport--native-token-memory-key base-url))
           (pending (gethash key hermes-dashboard-transport--native-refreshes))
           (shared (and pending (eq tokens (plist-get pending :tokens))))
           (operation (if shared pending
                        (list :tokens tokens :promise (hermes--promise-make)
                              :waiters nil :cancel nil))))
      (unless shared
        (puthash key operation hermes-dashboard-transport--native-refreshes))
      (let ((waiter (hermes-dashboard-transport--native-refresh-wait
                     base-url operation cancel-setter owner-current-p)))
        (unless shared
          (if (and (eq operation
                       (gethash key hermes-dashboard-transport--native-refreshes))
                   (hermes-dashboard-transport--native-refresh-current-p operation))
              (condition-case err
                  (hermes-dashboard-transport--native-refresh-start
                   base-url tokens operation)
                ((error quit)
                 (when (eq operation
                           (gethash key hermes-dashboard-transport--native-refreshes))
                   (remhash key hermes-dashboard-transport--native-refreshes))
                 (hermes--promise-reject
                  (plist-get operation :promise) (error-message-string err))))
            (when (eq operation
                      (gethash key hermes-dashboard-transport--native-refreshes))
              (remhash key hermes-dashboard-transport--native-refreshes))
            (hermes--promise-reject
             (plist-get operation :promise)
             "Native dashboard sign-in was superseded")))
        waiter)))))

(defun hermes-dashboard-transport--native-ensure-owned-tokens-async
    (base-url provider force-login interactive cancel-setter owner-current-p)
  "Continue usable native token resolution for BASE-URL under OWNER-CURRENT-P.
PROVIDER selects OAuth.  FORCE-LOGIN skips stored tokens; INTERACTIVE permits
login; CANCEL-SETTER owns startup work."
  (let ((stored (and (not force-login)
                     (hermes-dashboard-transport--native-token-load base-url))))
    (cond
     ((and stored
           (not (hermes-dashboard-transport--native-token-needs-refresh-p
                 stored)))
      (hermes--promise-resolved stored))
     ((and stored (hermes-transport--non-empty-string
                   (plist-get stored :refresh-token)))
      (hermes--promise-catch
       (hermes-dashboard-transport--native-refresh-async
        base-url stored cancel-setter owner-current-p)
       (lambda (reason)
         ;; Preserve the old store until an explicitly interactive login wins.
         (if (and interactive
                  (hermes-dashboard-transport--auth-error-p reason)
                  (eq stored (hermes-dashboard-transport--native-token-load
                              base-url)))
             (hermes-dashboard-transport--native-login-and-store-async
              base-url provider cancel-setter owner-current-p)
           (hermes--promise-rejected reason)))))
     (interactive
      (hermes-dashboard-transport--native-login-and-store-async
       base-url provider cancel-setter owner-current-p))
     (t
      (hermes--promise-rejected
       "Native dashboard sign-in requires explicit interactive authorization")))))

(defun hermes-dashboard-transport--native-ensure-tokens-async
    (base-url &optional provider force-login interactive cancel-setter
          owner-current-p)
  "Return a promise of usable native tokens for BASE-URL.
Optional PROVIDER is used for authorize/refresh.  When FORCE-LOGIN is non-nil,
skip stored tokens.  INTERACTIVE permits login; CANCEL-SETTER owns startup work.
OWNER-CURRENT-P guards native effects when non-nil."
  (if (hermes-dashboard-transport--native-owner-current-p owner-current-p)
      (hermes-dashboard-transport--native-ensure-owned-tokens-async
       base-url provider force-login interactive cancel-setter owner-current-p)
    (hermes--promise-rejected "Native dashboard sign-in was superseded")))

(defun hermes-dashboard-transport--remote-native-auth-async
    (host port base-url &optional status force-login interactive cancel-setter
          owner-current-p)
  "Return a promise of native PKCE WebSocket auth for HOST, PORT, BASE-URL.
Optional STATUS supplies the OAuth provider name.  FORCE-LOGIN skips stored
tokens.  INTERACTIVE permits login; CANCEL-SETTER owns native startup work.
OWNER-CURRENT-P guards native effects when non-nil."
  (let ((provider (and status
                       (hermes-dashboard-transport--status-oauth-provider
                        status))))
    (hermes--promise-then
     (hermes-dashboard-transport--native-ensure-tokens-async
      base-url provider force-login interactive cancel-setter owner-current-p)
     (lambda (tokens)
       (if (hermes-dashboard-transport--native-owner-current-p owner-current-p)
           (hermes-dashboard-transport--native-ticket-async
            host port base-url tokens cancel-setter owner-current-p)
         (hermes--promise-rejected
          "Native dashboard sign-in was superseded"))))))

(defvar hermes-dashboard-transport--api-auth-current-p nil
  "Optional REST consumer predicate captured by asynchronous authentication.")

(defvar hermes-dashboard-transport--api-auth-base-url nil
  "Endpoint pinned during REST auth without shadowing live browser ownership.")

(defun hermes-dashboard-transport--api-native-auth-async
    (base-url &optional status owner-current-p)
  "Return a promise of REST bearer auth for BASE-URL using native tokens.
Optional STATUS supplies the OAuth provider name.
OWNER-CURRENT-P guards credential persistence and delivery."
  (let ((provider (and status
                       (hermes-dashboard-transport--status-oauth-provider
                        status))))
    (hermes--promise-map
     (hermes-dashboard-transport--native-ensure-tokens-async
      base-url provider nil nil nil owner-current-p)
     (lambda (tokens)
       (let ((access (plist-get tokens :access-token))
             (refresh (plist-get tokens :refresh-token)))
         (list :native-tokens tokens :headers
               (list (cons "Authorization" (concat "Bearer " access)))
               :secrets (delq nil (list access refresh))))))))

(defun hermes-dashboard-transport--loopback-host-p (host)
  "Return non-nil when HOST names a loopback dashboard bind."
  (member (downcase (or host "")) '("localhost" "127.0.0.1" "::1" "[::1]")))

;;; Client secrets and redacted URLs

(defun hermes-dashboard-transport--client-secrets (client)
  "Return all known secret strings currently associated with CLIENT."
  (hermes-dashboard-transport--secret-list
   (append (list (hermes-dashboard-transport-client-token client)
                 (hermes-dashboard-transport-client-auth-token client))
           (hermes-dashboard-transport-client-secrets client))))

(defun hermes-dashboard-transport--client-redacted-websocket-url (client)
  "Return a safe display WebSocket URL for CLIENT."
  (or (hermes-dashboard-transport-client-redacted-websocket-url client)
      (hermes-dashboard-transport--redacted-websocket-url
       (hermes-dashboard-transport-client-host client)
       (hermes-dashboard-transport-client-port client))))

(defun hermes-dashboard-transport--client-websocket-url (client)
  "Return the tokenized WebSocket URL for CLIENT."
  (or (hermes-dashboard-transport-client-websocket-url client)
      (hermes-dashboard-transport--websocket-url
       (hermes-dashboard-transport-client-host client)
       (hermes-dashboard-transport-client-port client)
       (hermes-dashboard-transport-client-token client))))

(defun hermes-dashboard-transport--displayable-condition (condition)
  "Return CONDITION without the argument list of a failed connection.
`make-network-process' signals errors such as (file-error \"make client
process failed\" \"Connection refused\" :name ... :host ...), whose message
would otherwise list every connection argument after the reason."
  (if (and (eq (car-safe condition) 'file-error)
           (proper-list-p condition)
           (keywordp (nth 3 condition)))
      (list (car condition) (nth 1 condition) (nth 2 condition))
    condition))

(defun hermes-dashboard-transport--condition-message (client condition)
  "Return a user-displayable CONDITION message for CLIENT."
  (hermes-dashboard-transport--redact-secret
   (error-message-string
    (hermes-dashboard-transport--displayable-condition condition))
   (hermes-dashboard-transport--client-secrets client)))


;;; REST API and authentication

(defvar hermes-dashboard-transport--api-auth nil
  "Cached dashboard REST auth plist.
The value carries :base-url, :headers and :secrets.  Native authentication
also retains :native-tokens for expiry and credential-generation checks.")

(defun hermes-dashboard-transport--api-base-url ()
  "Return the configured dashboard REST base URL."
  (or (hermes-dashboard-transport--normalize-base-url
       hermes-dashboard-transport-url)
      (user-error "Set `hermes-dashboard-transport-url' to a Hermes dashboard URL")))

(defun hermes-dashboard-transport--basic-auth-request
    (base-url provider username password &optional next)
  "Return the password-login request plist for dashboard BASE-URL.
PROVIDER, USERNAME, PASSWORD, and NEXT (default \"\") form the JSON body.
The result carries :url, :method, :headers, :body, and :secrets, ready for
`hermes-dashboard-transport--http-json-request-async';
:secrets holds PASSWORD for redaction."
  (list :url (hermes-dashboard-transport--api-url
              base-url "/auth/password-login")
        :method "POST"
        :headers '(("Content-Type" . "application/json"))
        :body `((provider . ,provider)
                (username . ,username)
                (password . ,password)
                (next . ,(or next "")))
        :secrets (list password)))

(defun hermes-dashboard-transport--basic-login-request
    (base-url status &optional credentials)
  "Return the password-login request plist for BASE-URL described by STATUS.
Optional CREDENTIALS is a validated username/password plist.  Signals when
STATUS lacks a basic provider or auth-source has no credentials.  The password
is the sole entry of the request's :secrets list."
  (let ((provider (hermes-dashboard-transport--status-basic-provider status)))
    (unless provider
      (hermes-dashboard-transport--unsupported-remote-auth base-url))
    (let ((credentials
           (or credentials
               (hermes-dashboard-transport--remote-basic-credentials base-url))))
      (hermes-dashboard-transport--basic-auth-request
       base-url provider
       (plist-get credentials :username)
       (plist-get credentials :password)))))

(defun hermes-dashboard-transport--auth-error-p (reason)
  "Return non-nil when REASON is an HTTP 401 authentication failure.
Use only the structured HTTP status, never the diagnostic text.
Only an expired or rejected credential justifies dropping cached auth and
retrying; other failures (403, 404, 5xx, network) must not loop through
re-authentication."
  (pcase reason
    (`(hermes-dashboard-http-error ,_message 401) t)))

(defun hermes-dashboard-transport--api-auth-stale-p ()
  "Return non-nil when cached REST auth is expired, replaced or misrouted.
Keeps `hermes-dashboard-transport--api-auth' from serving credentials for a
previous `hermes-dashboard-transport-url' after the user switches dashboards."
  (let* ((auth hermes-dashboard-transport--api-auth)
         (base-url (plist-get auth :base-url))
         (tokens (plist-get auth :native-tokens)))
    (and auth
         (or (not (equal base-url
                         (or hermes-dashboard-transport--api-auth-base-url
                             (ignore-errors
                               (hermes-dashboard-transport--api-base-url)))))
             (and tokens
                  (or (hermes-dashboard-transport--native-token-needs-refresh-p
                       tokens)
                      (not (eq tokens
                               (hermes-dashboard-transport--native-token-load
                                base-url)))))))))

(defun hermes-dashboard-transport--query-string (query)
  "Return a URL query string for QUERY, an alist of (KEY . VALUE)."
  (if query
      (concat "?" (mapconcat (lambda (entry)
                               (hermes-dashboard-transport--query-pair
                                (car entry) (cdr entry)))
                             query "&"))
    ""))

(defun hermes-dashboard-transport--api-client-token (client)
  "Return CLIENT's dashboard session token, or nil."
  (and (hermes-dashboard-transport-client-p client)
       (hermes-transport--non-empty-string
        (hermes-dashboard-transport-client-token client))))

(defun hermes-dashboard-transport--api-client-base-url (client)
  "Return CLIENT's dashboard HTTP base URL, or the configured REST URL."
  (or (and (hermes-dashboard-transport-client-p client)
           (hermes-dashboard-transport-client-base-url client))
      (and (hermes-dashboard-transport-client-p client)
           (hermes-dashboard-transport-client-port client)
           (hermes-dashboard-transport--base-url
            (hermes-dashboard-transport-client-host client)
            (hermes-dashboard-transport-client-port client)))
      (hermes-dashboard-transport--api-base-url)))

(cl-defun hermes-dashboard-transport--api-request-plist
    (auth method path &key body query headers secrets timeout)
  "Return the REST request plist for METHOD PATH under resolved AUTH.
BODY, QUERY, HEADERS, SECRETS, and TIMEOUT extend the request; AUTH supplies
the base URL plus its own headers and secrets."
  (list :url (concat (hermes-dashboard-transport--api-url
                      (plist-get auth :base-url) path)
                     (hermes-dashboard-transport--query-string query))
        :method method
        :headers (append (plist-get auth :headers)
                         headers
                         (and body '(("Content-Type" . "application/json"))))
        :body body
        :timeout timeout
        :secrets (append secrets (plist-get auth :secrets))))

(defun hermes-dashboard-transport--api-client-auth (client)
  "Return a REST auth plist derived from CLIENT's live session token."
  (let ((token (hermes-dashboard-transport--api-client-token client)))
    (list :base-url (hermes-dashboard-transport--api-client-base-url client)
          :headers (and token (list (cons "X-Hermes-Session-Token" token)))
          :secrets (and token (list token)))))

(defun hermes-dashboard-transport--remote-status-async
    (base-url &optional cancel-setter)
  "Return a promise of the /api/status object from dashboard BASE-URL.
CANCEL-SETTER owns the in-flight request when non-nil."
  (hermes--promise-map
   (if (ignore-errors (hermes-dashboard-transport--discovery-url base-url))
       (funcall hermes-dashboard-transport-http-request-async-function
                (hermes-dashboard-transport--api-url base-url "/api/status")
                :bootstrap 'status :method "GET" :cancel-setter cancel-setter)
     (hermes-dashboard-transport--http-json-async
      (hermes-dashboard-transport--api-url base-url "/api/status")
      :cancel-setter cancel-setter))
   (lambda (response) (plist-get response :body))))

(defun hermes-dashboard-transport--api-token-auth-async
    (base-url &optional owner-current-p)
  "Resolve REST token auth for BASE-URL under OWNER-CURRENT-P."
  (hermes--promise-map
   (hermes-dashboard-transport--token-async base-url nil nil owner-current-p)
   (lambda (credential)
     (let ((token (plist-get credential :token)))
       (list :headers (list (cons "X-Hermes-Session-Token" token))
             :secrets (list token)
             :discovered-token (and (eq (plist-get credential :kind) 'discovered-token)
                                    token))))))

(defun hermes-dashboard-transport--api-basic-auth-async
    (base-url status &optional credentials)
  "Return REST cookie auth promise for BASE-URL, STATUS, and CREDENTIALS."
  (condition-case err
      (let* ((request (hermes-dashboard-transport--basic-login-request
                       base-url status credentials))
             (password (car (plist-get request :secrets))))
        (hermes--promise-then
         (hermes-dashboard-transport--http-json-request-async request)
         (lambda (response)
           (let ((cookies (hermes-dashboard-transport--response-cookie-header
                           response)))
             (if cookies
                 (list :headers (list (cons "Cookie" cookies))
                       :secrets (list password cookies))
               (hermes--promise-rejected
                "Hermes dashboard basic login returned no session cookies"))))))
    (error (hermes--promise-rejected (error-message-string err)))))

(defun hermes-dashboard-transport--api-authenticate-async ()
  "Return a promise of dashboard REST auth for `hermes-dashboard-transport-url'."
  (condition-case err
      (let ((base-url (or hermes-dashboard-transport--api-auth-base-url
                          (hermes-dashboard-transport--api-base-url)))
            (owner-current-p hermes-dashboard-transport--api-auth-current-p))
        (hermes--promise-map
         (pcase hermes-dashboard-transport-remote-auth-method
           ('token (hermes-dashboard-transport--api-token-auth-async
                    base-url owner-current-p))
           ('basic (hermes--promise-then
                    (hermes-dashboard-transport--remote-status-async base-url)
                    (lambda (status)
                      (hermes-dashboard-transport--api-basic-auth-async
                       base-url status))))
           ('native (hermes--promise-then
                     (hermes-dashboard-transport--remote-status-async base-url)
                     (lambda (status)
                       (hermes-dashboard-transport--api-native-auth-async
                        base-url status owner-current-p))))
           (_ (hermes--promise-then
               (hermes-dashboard-transport--remote-status-async base-url)
               (lambda (status)
                 (pcase (hermes-dashboard-transport--preferred-auto-auth
                         base-url status)
                   ('token
                    (hermes-dashboard-transport--api-token-auth-async
                     base-url owner-current-p))
                   (`(basic . ,credentials)
                    (hermes-dashboard-transport--api-basic-auth-async
                     base-url status credentials))
                   ('basic
                    (hermes-dashboard-transport--api-basic-auth-async
                     base-url status))
                   ('native
                    (hermes-dashboard-transport--api-native-auth-async
                     base-url status owner-current-p))
                   (_ (hermes-dashboard-transport--unsupported-remote-auth
                       base-url)))))))
         (lambda (auth) (append (list :base-url base-url) auth))))
    (error (hermes--promise-rejected (error-message-string err)))))

(defun hermes-dashboard-transport-api-auth-async (&optional refresh)
  "Return a promise of dashboard REST auth, re-resolving when REFRESH is non-nil.
The resolved auth is cached in `hermes-dashboard-transport--api-auth'.
Native expiry, replacement, or endpoint changes require fresh resolution."
  (when (or refresh (hermes-dashboard-transport--api-auth-stale-p))
    (setq hermes-dashboard-transport--api-auth nil))
  (if hermes-dashboard-transport--api-auth
      (hermes--promise-resolved hermes-dashboard-transport--api-auth)
    (let ((owner-current-p hermes-dashboard-transport--api-auth-current-p)
          (base (or hermes-dashboard-transport--api-auth-base-url
                    (hermes-dashboard-transport--api-base-url)))
          (pinned hermes-dashboard-transport--api-auth-base-url))
      (hermes--promise-map
       (hermes-dashboard-transport--api-authenticate-async)
       (lambda (auth)
         (unless (and (hermes-dashboard-transport--native-owner-current-p owner-current-p)
                      (or pinned (equal base (hermes-dashboard-transport--api-base-url))))
           (user-error "Dashboard authentication was superseded"))
         ;; A delayed acquisition must not replace a newer cached owner.
         (unless hermes-dashboard-transport--api-auth
           (setq hermes-dashboard-transport--api-auth auth))
         auth)))))

(defun hermes-dashboard-transport--api-response-body (method path response)
  "Project RESPONSE for REST METHOD PATH without losing editable JSON types."
  (cond
   ((and (equal method "POST")
         (string-match-p "\\`/api/dashboard/agent-plugins/[^/]+/update\\'" path))
    ;; Consent receipts must distinguish explicit false from null or {}.
    (hermes-transport-json-parse-lossless (plist-get response :body-text)))
   ((and (equal method "GET") (equal path "/api/config"))
    (let ((text (plist-get response :body-text)))
      ;; Never reconstruct editable configuration from the lossy event body.
      (unless (and (stringp text) (string-match-p "\\`[ \t\r\n]*{" text))
        (error "Dashboard configuration requires a raw JSON object"))
      (condition-case nil
          (json-parse-string text :object-type 'alist :array-type 'array
                             :false-object :false :null-object :null)
        (json-error (error "Dashboard configuration is not valid JSON")))))
   (t (plist-get response :body))))

(defvar hermes-dashboard-transport--api-dispatch-guard nil
  "Optional predicate authorizing browser mutations at HTTP transport entry.
The asynchronous REST helper captures this dynamic binding across auth waits.")

(defun hermes-dashboard-transport--api-reject-auth (auth)
  "Invalidate only rejected AUTH, leaving newer credentials untouched."
  (when (eq auth hermes-dashboard-transport--api-auth)
    (setq hermes-dashboard-transport--api-auth nil))
  (when-let* ((tokens (plist-get auth :native-tokens))
              ((eq tokens (hermes-dashboard-transport--native-token-load
                           (plist-get auth :base-url)))))
    ;; Mark this in-memory generation unusable without changing disk or
    ;; automatically replaying a mutation whose outcome may be unknown.
    (setf (plist-get tokens :expires-at) 0)))

(cl-defun hermes-dashboard-transport--api-request-1-async
    (method path &key body query headers secrets timeout retry base-url current-p)
  "Return a promise of dashboard REST METHOD PATH using resolved auth.
BODY, QUERY, HEADERS, SECRETS, and TIMEOUT extend the request; RETRY refreshes
auth and retries once on HTTP 401.  BASE-URL, when non-nil, pins
authentication and retries to that dashboard endpoint.
CURRENT-P, when non-nil, must authorize each HTTP dispatch after auth."
  (let ((base-url (or base-url
                      (hermes-dashboard-transport--api-base-url))))
    (hermes--promise-then
     ;; Native auth can check its owner synchronously.  Pin auth separately
     ;; from the live URL, and unwind before immediate dispatch continuations.
     (let ((hermes-dashboard-transport--api-auth-base-url base-url)
           (hermes-dashboard-transport--api-auth-current-p current-p))
       (hermes-dashboard-transport-api-auth-async))
     (lambda (auth)
       (when (and current-p (not (funcall current-p)))
         (error "Retired browser operation"))
       (let ((request (hermes-dashboard-transport--api-request-plist
                       auth method path :body body :query query
                       :headers headers :secrets secrets :timeout timeout)))
         (hermes--promise-catch
          (hermes--promise-map
           (hermes-dashboard-transport--http-json-request-async request)
           (lambda (response)
             (hermes-dashboard-transport--api-response-body method path response)))
          (lambda (reason)
            (when (hermes-dashboard-transport--auth-error-p reason)
              (hermes-dashboard-transport--api-reject-auth auth))
            (if (and retry (hermes-dashboard-transport--auth-error-p reason))
                (hermes-dashboard-transport--api-request-1-async
                 method path :body body :query query :headers headers
                 :secrets secrets :timeout timeout :retry nil
                 :base-url base-url :current-p current-p)
              (hermes--promise-rejected
               (hermes-dashboard-transport--redact-secret
                reason (plist-get request :secrets)))))))))))

(defun hermes-dashboard-transport--api-client-guard (client current-p)
  "Capture CLIENT's endpoint and generation, extending CURRENT-P."
  (let ((base (copy-sequence (hermes-dashboard-transport--api-client-base-url client)))
        (generation (hermes-dashboard-transport-client-generation client)))
    (lambda ()
      (and (not (hermes-dashboard-transport-client-stopping-p client))
           (= generation (hermes-dashboard-transport-client-generation client))
           (equal base (hermes-dashboard-transport--api-client-base-url client))
           (or (not current-p) (funcall current-p))))))

(cl-defun hermes-dashboard-transport--api-request-with-client-async
    (client method path &key body query headers secrets timeout current-p)
  "Return a promise of dashboard REST METHOD PATH using CLIENT's session token.
BODY, QUERY, HEADERS, SECRETS, and TIMEOUT extend the request.
CURRENT-P fences recovery.  Only discovered tokens permit one GET retry."
  (let* ((auth (hermes-dashboard-transport--api-client-auth client))
         (token (hermes-dashboard-transport-client-token client))
         (base (plist-get auth :base-url))
         (cached hermes-dashboard-transport--api-auth)
         (discovered (eq (hermes-dashboard-transport-client-credential-kind client)
                         'discovered-token))
         (current (hermes-dashboard-transport--api-client-guard client current-p)))
    (hermes--promise-catch
     (hermes--promise-map
      (hermes-dashboard-transport--http-json-request-async
       (hermes-dashboard-transport--api-request-plist
        auth method path :body body :query query :headers headers :secrets secrets
        :timeout timeout))
      (lambda (response)
        (hermes-dashboard-transport--api-response-body method path response)))
     (lambda (reason)
       (if (and discovered (hermes-dashboard-transport--auth-error-p reason)
                (funcall current)
                (eq token (hermes-dashboard-transport-client-token client)))
           (progn
             (setf (hermes-dashboard-transport-client-token client) nil)
             (when (and (eq cached hermes-dashboard-transport--api-auth)
                        (equal base (plist-get cached :base-url))
                        (equal token (plist-get hermes-dashboard-transport--api-auth :discovered-token)))
               (setq hermes-dashboard-transport--api-auth nil))
             (if (equal method "GET")
                 (hermes-dashboard-transport--api-request-1-async
                  method path :body body :query query :headers headers :secrets secrets
                  :timeout timeout :base-url base :current-p current)
               (hermes--promise-rejected reason)))
         (hermes--promise-rejected reason))))))

(cl-defun hermes-dashboard-transport-api-request-async
    (method path &key body query headers secrets client timeout current-p)
  "Return a promise of authenticated dashboard REST METHOD PATH.
BODY, QUERY, HEADERS, SECRETS, and TIMEOUT extend the request.
CLIENT pins the dashboard base URL.  Its live session token is used when
present; otherwise REST auth is resolved for that endpoint.
CURRENT-P optionally fences reads as well as writes across authentication."
  (hermes--promise-catch
   (let* ((guard (or current-p
                     (and (not (equal method "GET"))
                          hermes-dashboard-transport--api-dispatch-guard)))
          (discovered (and (hermes-dashboard-transport-client-p client)
                           (eq (hermes-dashboard-transport-client-credential-kind client)
                               'discovered-token)))
          (current-p (if discovered
                         (hermes-dashboard-transport--api-client-guard client guard)
                       guard)))
     (when (and current-p (not (funcall current-p)))
       (error "Retired browser operation"))
     (cond
      ((hermes-dashboard-transport--api-client-token client)
       (hermes-dashboard-transport--api-request-with-client-async
        client method path :body body :query query :headers headers
        :secrets secrets :timeout timeout :current-p current-p))
      ((hermes-dashboard-transport-client-p client)
       (hermes-dashboard-transport--api-request-1-async
        method path :body body :query query :headers headers :secrets secrets
        :timeout timeout :retry (equal method "GET")
        :base-url (hermes-dashboard-transport--api-client-base-url client)
        :current-p current-p))
      (t
       (hermes-dashboard-transport--api-request-1-async
        method path :body body :query query :headers headers :secrets secrets
        :timeout timeout :retry (equal method "GET") :current-p current-p))))
   (lambda (reason)
     (hermes--promise-rejected
      (hermes-dashboard-transport--redact-secret reason secrets)))))

;;; Stored message history

(defun hermes-dashboard-transport--history-page-size (result offset)
  "Validate RESULT at OFFSET and return its bounded page size."
  (let* ((page (hermes-transport--get result 'pagination))
         (messages (hermes-transport--get result 'messages))
         (limit (hermes-transport--get page 'limit)))
    (unless (and (or (listp messages) (vectorp messages))
                 (integerp limit) (< 0 limit) (<= limit 500)
                 (<= (length messages) limit)
                 (equal (hermes-transport--get page 'offset) offset)
                 (equal (hermes-transport--get page 'order) "oldest")
                 (equal (hermes-transport--get page 'returned) (length messages)))
      (error "Inconsistent stored history page"))
    limit))

(defun hermes-dashboard-transport--history-page
    (client path query current-p offset pages session-id done)
  "Read a history page on CLIENT at PATH with QUERY and CURRENT-P.
OFFSET advances chronological PAGES; SESSION-ID fences the resolved lineage.
Settle DONE once the last page arrives, or reject it on any failed read."
  (hermes--promise-catch
   (hermes--promise-then
    (hermes-dashboard-transport-api-request-async
     "GET" path :client client :current-p current-p
     :query (append query `((limit . 500) (offset . ,offset) (order . "oldest"))))
    (lambda (result)
      (when (and current-p (not (funcall current-p)))
        (error "Retired stored history request"))
      (let* ((limit (hermes-dashboard-transport--history-page-size result offset))
             (id (hermes-transport--get result 'session_id))
             (messages (append (hermes-transport--get result 'messages) nil))
             (pages (cons messages pages)))
        (when (and session-id (not (equal session-id id)))
          (error "Stored history session changed during paging"))
        (if (= (length messages) limit)
            (progn
              (hermes-dashboard-transport--history-page
               client path query current-p (+ offset limit) pages id done)
              nil)
          (hermes--promise-resolve
           done `((messages . ,(apply #'append (nreverse pages)))
                  (count . ,(+ offset (length messages)))))))))
   (lambda (reason) (hermes--promise-reject done reason))))

(defun hermes-dashboard-transport-session-messages-async
    (client session-id &optional profile current-p)
  "Return complete chronological stored SESSION-ID messages through CLIENT.
PROFILE, when non-nil, pins the database on every bounded REST page.
CURRENT-P fences dispatch after authentication and every page's completion.
Reject partial failures; offset pages are not an atomic backend snapshot."
  (let ((done (hermes--promise-make)))
    (hermes-dashboard-transport--history-page
     client (concat "/api/sessions/" (url-hexify-string session-id) "/messages")
     (and profile `((profile . ,(copy-sequence profile)))) current-p 0 nil nil done)
    done))

;;; Profile and model caches

(defvar hermes-dashboard-transport--profile-cache nil
  "Cached `/api/profiles' payloads as an alist of (BASE-URL . PAYLOAD).")

(defun hermes-dashboard-transport--cache-base-url (&optional client)
  "Return the normalized endpoint identity for CLIENT or the configured URL."
  (ignore-errors
    (hermes-dashboard-transport--normalize-base-url
     (cond
      (client (hermes-dashboard-transport--api-client-base-url client))
      ((and hermes-instances (hermes-instance--valid-p hermes-instance))
       (hermes-instance-url hermes-instance))
      (hermes-instances
       (and-let* ((instance (hermes-instance-context)))
         (hermes-instance-url instance)))
      (t (hermes-dashboard-transport--api-client-base-url nil))))))

(defun hermes-dashboard-transport--endpoint-cache-get (cache base-url)
  "Return the payload in endpoint CACHE for BASE-URL.
Also accepts the single-entry cache shape used before endpoint isolation."
  (if (keywordp (car-safe cache))
      (and (equal (plist-get cache :base-url) base-url)
           (plist-get cache :payload))
    (cdr (assoc base-url cache))))

(defun hermes-dashboard-transport--endpoint-cache-put
    (cache base-url payload)
  "Return CACHE with PAYLOAD stored for BASE-URL."
  (let ((entries (unless (keywordp (car-safe cache)) cache)))
    (cons (cons base-url payload)
          (cl-remove base-url entries :key #'car :test #'equal))))

(defun hermes-dashboard-transport--store-profile-cache (payload &optional base-url)
  "Cache PAYLOAD for BASE-URL and return it.
BASE-URL defaults to the currently configured dashboard endpoint."
  (setq hermes-dashboard-transport--profile-cache
        (hermes-dashboard-transport--endpoint-cache-put
         hermes-dashboard-transport--profile-cache
         (or base-url (hermes-dashboard-transport--cache-base-url)) payload))
  payload)

(defun hermes-dashboard-transport-cached-profile-list (&optional client)
  "Return cached `/api/profiles' for CLIENT's endpoint, or nil.
The cache is warmed by `hermes-dashboard-transport-profile-list-async'."
  (hermes-dashboard-transport--endpoint-cache-get
   hermes-dashboard-transport--profile-cache
   (hermes-dashboard-transport--cache-base-url client)))

(defvar hermes-dashboard-transport--model-options-cache nil
  "Cached `model.options' payloads as an alist of (BASE-URL . PAYLOAD).
The provider/model catalog is dashboard-global -- disk config plus the curated
model list -- so it is shared across sessions for the same endpoint.
Explicit model pickers refresh it; completion uses the last accepted payload.
Saving an API key or closing Hermes invalidates it;
see `hermes-dashboard-transport-invalidate-model-options'.")

(defvar hermes-dashboard-transport--model-options-requests nil
  "Latest model catalog request tokens as an alist of (BASE-URL . TOKEN).
Only the latest fetch for an endpoint may update its completion cache.")

(defun hermes-dashboard-transport--store-model-options (payload &optional base-url)
  "Cache PAYLOAD for BASE-URL and return it.
BASE-URL defaults to the currently configured dashboard endpoint."
  (setq hermes-dashboard-transport--model-options-cache
        (hermes-dashboard-transport--endpoint-cache-put
         hermes-dashboard-transport--model-options-cache
         (or base-url (hermes-dashboard-transport--cache-base-url)) payload))
  payload)

(defun hermes-dashboard-transport-cached-model-options (&optional client)
  "Return cached `model.options' for CLIENT's endpoint, or nil.
The cache is warmed by `hermes-dashboard-transport-model-options-cached' and is
discarded when `hermes-dashboard-transport-invalidate-model-options' is called."
  (hermes-dashboard-transport--endpoint-cache-get
   hermes-dashboard-transport--model-options-cache
   (hermes-dashboard-transport--cache-base-url client)))

(defun hermes-dashboard-transport-invalidate-model-options ()
  "Discard any cached `model.options' payload.
Callers that change provider authentication -- for example after saving an API
key -- call this so completion refetches the full list.  Pending fetches
lose permission to cache their replies, but still settle their callers."
  (setq hermes-dashboard-transport--model-options-cache nil
        hermes-dashboard-transport--model-options-requests nil))

(defun hermes-dashboard-transport-profile-list-async (&optional client)
  "Return a promise of `/api/profiles', warming the profile cache on success.
When CLIENT is non-nil, authenticate with its live dashboard session token.
Resolves without blocking Emacs, so callers can warm the cache eagerly (for
example when the dashboard opens)."
  (let ((base-url (hermes-dashboard-transport--cache-base-url client)))
    (hermes--promise-map
     (hermes-dashboard-transport-api-request-async
      "GET" "/api/profiles" :client client)
     (lambda (payload)
       (hermes-dashboard-transport--store-profile-cache payload base-url)))))

;;; Remote authentication

(defun hermes-dashboard-transport--response-header-values (response name)
  "Return all header values named NAME in RESPONSE."
  (let ((needle (downcase name)))
    (delq nil
          (mapcar (lambda (header)
                    (and (equal (car header) needle) (cdr header)))
                  (plist-get response :headers)))))

(defun hermes-dashboard-transport--response-cookie-header (response)
  "Return Cookie header value assembled from RESPONSE Set-Cookie headers."
  (let ((cookies (delq nil
                       (mapcar (lambda (header)
                                 (and-let* ((pair (car (split-string
                                                        header ";" t))))
                                   (string-trim pair)))
                               (hermes-dashboard-transport--response-header-values
                                response "set-cookie")))))
    (and cookies (string-join cookies "; "))))

(defun hermes-dashboard-transport--status-auth-required-p (status)
  "Return non-nil when STATUS reports a gated dashboard."
  (eq (hermes-transport--get status 'auth_required) t))

(defun hermes-dashboard-transport--status-auth-providers (status)
  "Return auth provider names from STATUS as strings."
  (mapcar #'hermes-transport--scalar-string
          (or (hermes-transport--get status 'auth_providers) '())))

(defun hermes-dashboard-transport--status-basic-provider (status)
  "Return the basic/password auth provider name from STATUS, if present."
  (cl-find "basic"
           (hermes-dashboard-transport--status-auth-providers status)
           :test #'equal))

(defun hermes-dashboard-transport--auth-source-hosts (base-url)
  "Return auth-source host aliases for dashboard BASE-URL."
  (let* ((parsed (url-generic-parse-url base-url))
         (scheme (url-type parsed))
         (host (url-host parsed))
         (port (url-port parsed))
         (origin (and scheme host
                      (format "%s://%s%s"
                              scheme
                              (hermes-dashboard-transport--host-for-url host)
                              (if port (format ":%d" port) "")))))
    (cl-remove-duplicates
     (delq nil (list base-url origin
                     (and host port (format "%s:%d" host port))
                     host))
     :test #'equal)))

(defun hermes-dashboard-transport--require-auth-source ()
  "Ensure auth-source is available for remote credential lookup."
  (unless (or (fboundp 'auth-source-search)
              (require 'auth-source nil t))
    (user-error "Remote Hermes dashboard credentials require auth-source")))

(defun hermes-dashboard-transport--auth-source-entry (base-url &rest args)
  "Return first auth-source entry for BASE-URL using ARGS."
  (hermes-dashboard-transport--require-auth-source)
  (catch 'entry
    (dolist (host (hermes-dashboard-transport--auth-source-hosts base-url))
      (when-let* ((entries (apply #'auth-source-search
                                  :host host :max 1 args)))
        (throw 'entry (car entries))))
    nil))

(defun hermes-dashboard-transport--stored-basic-credentials (base-url)
  "Return validated stored basic credentials for BASE-URL, or nil."
  (condition-case nil
      (hermes-dashboard-transport--remote-basic-credentials base-url)
    (error nil)))

(defun hermes-dashboard-transport--preferred-auto-auth (base-url status)
  "Return automatic auth method for BASE-URL described by STATUS."
  (if (not (hermes-dashboard-transport--status-auth-required-p status))
      'token
    (let ((basic-provider
           (hermes-dashboard-transport--status-basic-provider status))
          (native-p
           (hermes-dashboard-transport--status-supports-native-pkce-p status)))
      (cond
       ((and basic-provider native-p)
        (if-let* ((credentials
                   (hermes-dashboard-transport--stored-basic-credentials
                    base-url)))
            (cons 'basic credentials)
          'native))
       (native-p 'native)
       (basic-provider 'basic)))))

(defun hermes-dashboard-transport--auth-source-secret (entry)
  "Return secret string from auth-source ENTRY."
  (and-let* ((secret (plist-get entry :secret)))
    (if (functionp secret) (funcall secret) secret)))

(define-error 'hermes-dashboard-token-missing
  "No dashboard session token configured" 'user-error)

(defun hermes-dashboard-transport--discovery-url (base-url)
  "Return the bootstrap URL for IPv4 loopback BASE-URL, or signal.
Do not trust DNS names, URL credentials, or alternate numeric spellings."
  (unless (and (stringp base-url)
               (string-match-p
                "\\`https?://127\\.0\\.0\\.1\\(?::[0-9]+\\)?\\(?:/[^?#[:space:]\\\\]*\\)?\\'"
                base-url))
    (user-error "Automatic token discovery requires 127.0.0.1; configure a session token for other hosts"))
  (concat (hermes-dashboard-transport--normalize-base-url base-url) "/"))

(defun hermes-dashboard-transport--bootstrap-token (response)
  "Return the ungated session token from bootstrap RESPONSE, or signal.
Parse only the released literal assignments, never evaluate JavaScript.
Reject ambiguous, malformed, oversized, or non-HTML responses without echoes."
  (let ((case-fold-search nil)
        (text (plist-get response :body-text))
        (content-type (cdr (assoc "content-type" (plist-get response :headers))))
        (token-re "window\\.__HERMES_SESSION_TOKEN__[ \t]*=[ \t]*\\(\"[^\"\r\n]*\"\\)[ \t]*;")
        (gate-re "window\\.__HERMES_AUTH_REQUIRED__[ \t]*=[ \t]*false[ \t]*;"))
    (unless (and (eql (plist-get response :status) 200)
                 (stringp content-type)
                 (string-match-p "\\`text/html\\(?:;\\|\\'\\)" content-type)
                 (stringp text) (<= (length text) 1048576)
                 (= (length (split-string text "window\\.__HERMES_SESSION_TOKEN__")) 2)
                 (= (length (split-string text "window\\.__HERMES_AUTH_REQUIRED__")) 2)
                 (string-match-p gate-re text)
                 (string-match token-re text))
      (user-error "Dashboard did not supply an ungated session token"))
    (let ((token (condition-case nil
                     (json-parse-string (match-string 1 text))
                   (error nil))))
      (unless (and (stringp token)
                   (string-match-p "\\`[A-Za-z0-9_-]\\{1,512\\}\\'" token))
        (user-error "Dashboard supplied an invalid session token"))
      token)))

(defun hermes-dashboard-transport--webapp-page-p (response)
  "Return non-nil when RESPONSE is a token-withheld Hermes Webapp page.
Hermes 1.x Webapp pages keep `window.__HERMES_SESSION_TOKEN__' out of the
HTML on purpose and name their surface instead."
  (let ((case-fold-search nil)
        (text (plist-get response :body-text))
        (content-type (cdr (assoc "content-type" (plist-get response :headers)))))
    (and (eql (plist-get response :status) 200)
         (stringp content-type)
         (string-match-p "\\`text/html\\(?:;\\|\\'\\)" content-type)
         (stringp text) (<= (length text) 1048576)
         (not (string-match-p "window\\.__HERMES_SESSION_TOKEN__" text))
         (= (length (split-string text "window\\.__HERMES_AUTH_REQUIRED__")) 2)
         (string-match-p
          "window\\.__HERMES_AUTH_REQUIRED__[ \t]*=[ \t]*false[ \t]*;" text)
         (= (length (split-string text "window\\.__HERMES_UI_SURFACE__")) 2)
         (string-match-p
          "window\\.__HERMES_UI_SURFACE__[ \t]*=[ \t]*\"webapp\"[ \t]*;" text))))

(defun hermes-dashboard-transport--private-file-p (path)
  "Return non-nil when PATH is a regular file readable only by its owner.
The superuser may read another user's private Hermes credential."
  (and (file-regular-p path)
       (not (file-symlink-p path))
       (or (eq system-type 'windows-nt)
           (let ((attributes (file-attributes path))
                 (modes (file-modes path)))
             (and attributes modes
                  (eql 0 (user-uid))
                  (zerop (logand modes #o077))))
           (let ((attributes (file-attributes path))
                 (modes (file-modes path)))
             (and attributes modes
                  (eql (nth 2 attributes) (user-uid))
                  (zerop (logand modes #o077)))))))

(defun hermes-dashboard-transport--webapp-token-file (path)
  "Return the token in Hermes Webapp credential file PATH, or nil.
Missing, unsafe, unreadable, or malformed files yield nil."
  (when (and (stringp path)
             (hermes-dashboard-transport--private-file-p path))
    (condition-case nil
        (let ((token (with-temp-buffer
                       (insert-file-contents path)
                       (string-trim (buffer-string)))))
          (and (string-match-p "\\`[A-Za-z0-9_-]\\{43\\}\\'" token)
               token))
      (error nil))))

(defun hermes-dashboard-transport--hermes-home-directories ()
  "Return candidate Hermes home directories for local credential lookup."
  (delete-dups
   (delq nil
         (list
          (let ((home (getenv "HERMES_HOME")))
            (and (stringp home)
                 (not (string-empty-p (string-trim home)))
                 (expand-file-name (string-trim home))))
          (expand-file-name "~/.hermes")
          (let ((local (getenv "LOCALAPPDATA")))
            (and (eq system-type 'windows-nt)
                 (stringp local) (not (string-empty-p local))
                 (expand-file-name "hermes" local)))))))

(defun hermes-dashboard-transport--webapp-session-token ()
  "Return the local Hermes Webapp session token from its credential file, or nil.
The gateway stores the browser credential in `webapp/session-token' under
its Hermes home (`HERMES_HOME' or the default `~/.hermes')."
  (catch 'token
    (dolist (home (hermes-dashboard-transport--hermes-home-directories))
      (when-let* ((token (hermes-dashboard-transport--webapp-token-file
                          (expand-file-name "webapp/session-token" home))))
        (throw 'token token)))
    nil))

(defvar hermes-dashboard-transport--prompted-token-memory
  (make-hash-table :test #'equal)
  "Process-local prompted session tokens keyed by normalized base URL.")

(defconst hermes-dashboard-transport--token-regexp
  "\\`[A-Za-z0-9_-]\\{1,512\\}\\'"
  "Regexp matching a valid dashboard session token.")

(defun hermes-dashboard-transport--token-valid-p (token)
  "Return non-nil when TOKEN is a syntactically valid dashboard token."
  (and (stringp token)
       (string-match-p hermes-dashboard-transport--token-regexp token)))

(defun hermes-dashboard-transport--token-store-available-p ()
  "Return non-nil when EPG can reach a usable GnuPG installation.
Boxes without the `gpg' executable keep prompted tokens in memory only."
  (and (require 'epg nil t)
       (require 'epa-file nil t)
       (condition-case nil
           (let ((program (epg-context-program
                           (epg-make-context 'OpenPGP))))
             (and (stringp program)
                  (or (file-executable-p program)
                      (executable-find program))
                  t))
         (error nil))))

(defun hermes-dashboard-transport--token-store-file (base-url)
  "Return the encrypted token store file for dashboard BASE-URL.
The normalized endpoint URL is slugged for readability and suffixed with
the first 16 hex digits of its SHA-256 digest, so every dashboard endpoint
maps to a unique file."
  (let* ((url (or (hermes-dashboard-transport--normalize-base-url base-url)
                  (user-error "Dashboard endpoint URL is required")))
         (slug (replace-regexp-in-string
                "[^A-Za-z0-9.-]+" "-"
                (replace-regexp-in-string
                 "\\`[A-Za-z][A-Za-z0-9+.-]*://" "" url)))
         (slug (if (> (length slug) 48) (substring slug 0 48) slug))
         (digest (secure-hash 'sha256 url)))
    (expand-file-name
     (format "dashboard-token-%s-%s.gpg"
             (if (string-empty-p slug) "endpoint" slug)
             (substring digest 0 16))
     hermes-dashboard-transport-token-store-directory)))

(defun hermes-dashboard-transport--token-store-recipients (context)
  "Return encrypt-capable EPG keys for CONTEXT.
Use `hermes-dashboard-transport-token-gpg-recipient' when set, otherwise
every encrypt-capable secret key in the local keyring."
  (let* ((name hermes-dashboard-transport-token-gpg-recipient)
         (keys (if (and (stringp name)
                        (not (string-empty-p (string-trim name))))
                   (epg-list-keys context (string-trim name))
                 (epg-list-keys context nil t)))
         (keys (cl-remove-if-not
                (lambda (key)
                  (cl-some
                   (lambda (sub-key)
                     (memq 'encrypt
                           (epg-sub-key-capability sub-key)))
                   (epg-key-sub-key-list key)))
                keys)))
    (unless keys
      (user-error
       (concat "No encrypt-capable GPG key for the Hermes dashboard"
               " token store; set"
               " `hermes-dashboard-transport-token-gpg-recipient'")))
    keys))

(defun hermes-dashboard-transport--token-store-save (base-url token)
  "Encrypt TOKEN and write it to BASE-URL's token store file.
Return the written file name.  The ciphertext is ASCII armored and replaces
the endpoint's file atomically with owner-only permissions.  Signal a
`user-error' when GnuPG is not available."
  (unless (hermes-dashboard-transport--token-store-available-p)
    (user-error "GnuPG is not available for the dashboard token store"))
  (let* ((file (hermes-dashboard-transport--token-store-file base-url))
         (directory (file-name-directory file))
         (context (epg-make-context 'OpenPGP t))
         (recipients
          (hermes-dashboard-transport--token-store-recipients context))
         (cipher (epg-encrypt-string context (concat token "\n") recipients)))
    (unless (file-directory-p directory)
      (make-directory directory t)
      (set-file-modes directory #o700))
    ;; `epa-file' registers a file-name handler for .gpg paths that prompts
    ;; and waits in batch; write and rename the ciphertext without it.
    (let ((file-name-handler-alist nil)
          (coding-system-for-write 'utf-8-unix)
          (temp-file (make-temp-file
                      (expand-file-name ".dashboard-token-" directory)
                      nil ".tmp")))
      (unwind-protect
          (progn
            (write-region cipher nil temp-file nil 'quiet)
            (set-file-modes temp-file #o600)
            (rename-file temp-file file t))
        (when (file-exists-p temp-file)
          (delete-file temp-file))))
    file))

(defun hermes-dashboard-transport--token-store-read (base-url)
  "Return the stored dashboard token for BASE-URL, or nil.
Read the endpoint's `.gpg' file synchronously in a temporary buffer with
the `epa-file' handler, so EPA can decrypt it and ask for a passphrase
when needed.  Missing, unreadable, undecryptable, or malformed files yield
nil, as does a box without usable GnuPG."
  (when (hermes-dashboard-transport--token-store-available-p)
    (let ((file (hermes-dashboard-transport--token-store-file base-url)))
      (when (and (file-regular-p file)
                 (not (file-symlink-p file)))
        (condition-case nil
            (let ((token
                   (with-temp-buffer
                     (let ((epa-inhibit nil)
                           (file-name-handler-alist
                            (cons (cons "\\.gpg\\(~\\|\\.~[0-9]+~\\)?\\'"
                                        'epa-file-handler)
                                  file-name-handler-alist)))
                       (insert-file-contents file))
                     (string-trim (buffer-string)))))
              (and (hermes-dashboard-transport--token-valid-p token)
                   token))
          (error nil))))))

(defun hermes-dashboard-transport--prompt-session-token-input (base-url)
  "Prompt for BASE-URL's session token and return the trimmed answer.
Return nil when prompting is unavailable, cancelled, or answered with an
empty string.  The answer is not checked or saved here."
  (when (and (not noninteractive)
             (functionp hermes-dashboard-transport-token-prompt-function))
    (let ((input
           (condition-case nil
               (funcall hermes-dashboard-transport-token-prompt-function
                        (format "Hermes dashboard session token for %s: "
                                base-url))
             ((error quit) nil))))
      (when (stringp input)
        (let ((token (string-trim input)))
          (and (not (string-empty-p token)) token))))))

(defun hermes-dashboard-transport--save-prompted-token (key token)
  "Cache TOKEN in process memory under KEY, save it, and return it.
The token is written to the endpoint's encrypted store file through
Emacs's built-in EPG support when GnuPG is available."
  (puthash key token hermes-dashboard-transport--prompted-token-memory)
  (if (hermes-dashboard-transport--token-store-available-p)
      (condition-case err
          (hermes-dashboard-transport--token-store-save key token)
        (error
         (message "Could not save Hermes dashboard token: %s"
                  (error-message-string err))))
    (message
     (concat "GnuPG unavailable; keeping Hermes"
             " dashboard token in memory only")))
  token)

(defun hermes-dashboard-transport--prompt-session-token-async
    (base-url key cancel-setter owner-current-p)
  "Prompt for BASE-URL's session token until the server accepts it.
Validate every answer against the dashboard asynchronously before saving
it: a syntactically invalid answer or an HTTP 401 rejection is announced
with a message and prompted again; other validation failures reject the
promise.  Resolve to the accepted token, or nil when prompting is
unavailable or cancelled.  The accepted token is cached in process memory
under KEY and saved to the endpoint's encrypted store file when GnuPG is
available.  CANCEL-SETTER owns the validation request and
OWNER-CURRENT-P fences every async continuation."
  (cl-labels
      ((ask ()
         (let ((token
                (hermes-dashboard-transport--prompt-session-token-input
                 base-url)))
           (cond
            ((null token) (hermes--promise-resolved nil))
            ((not (hermes-dashboard-transport--token-valid-p token))
             (message "Invalid dashboard session token; try again")
             (ask))
            (t
             (hermes--promise-map
              (hermes-dashboard-transport--validate-session-token-async
               base-url token cancel-setter)
              (lambda (valid-p)
                (unless (hermes-dashboard-transport--native-owner-current-p
                         owner-current-p)
                  (user-error "Dashboard authentication was superseded"))
                (if valid-p
                    (hermes-dashboard-transport--save-prompted-token
                     key token)
                  (message
                   "Dashboard rejected the session token; try again")
                  (ask)))))))))
    (ask)))

(defconst hermes-dashboard-transport--token-check-path "/api/profiles"
  "Dashboard REST path that rejects a stale session token with HTTP 401.")

(defun hermes-dashboard-transport--validate-session-token-async
    (base-url token cancel-setter)
  "Validate TOKEN against the dashboard at BASE-URL asynchronously.
Return a promise resolving to non-nil when the server accepts TOKEN and
to nil when it rejects TOKEN with HTTP 401.  Other failures reject.
CANCEL-SETTER owns the validation request when non-nil."
  (let ((request
         (list :url (hermes-dashboard-transport--api-url
                      base-url hermes-dashboard-transport--token-check-path)
               :method "GET"
               :headers (list (cons "X-Hermes-Session-Token" token))
               :secrets (list token))))
    (hermes--promise-catch
     (hermes--promise-map
      (hermes-dashboard-transport--http-json-request-async
       request cancel-setter)
      (lambda (_response) t))
     (lambda (reason)
       (if (hermes-dashboard-transport--auth-error-p reason)
           (hermes--promise-resolved nil)
         (hermes--promise-rejected reason))))))

(defun hermes-dashboard-transport--prompted-session-token-async
    (base-url cancel-setter owner-current-p)
  "Resolve BASE-URL's session token from memory, store, or a prompt.
Check process memory first, then the endpoint's `.gpg' file under
`hermes-dashboard-transport-token-store-directory', verifying a stored
token against the server.  A missing, unreadable, invalid, or rejected
token prompts interactively; the answer is validated against the server
before it is saved into the encrypted store through Emacs's built-in EPG
support, and a rejected answer is announced and prompted again.  The
accepted token is kept in process memory.
CANCEL-SETTER owns the validation request and OWNER-CURRENT-P fences the
async continuation."
  (let ((key (or (hermes-dashboard-transport--normalize-base-url base-url)
                 base-url)))
    (or (when-let* ((cached
                     (gethash
                      key
                      hermes-dashboard-transport--prompted-token-memory)))
          (hermes--promise-resolved cached))
        (if-let* ((stored (hermes-dashboard-transport--token-store-read key)))
            (hermes--promise-map
             (hermes-dashboard-transport--validate-session-token-async
              base-url stored cancel-setter)
             (lambda (valid-p)
               (unless (hermes-dashboard-transport--native-owner-current-p
                        owner-current-p)
                 (user-error "Dashboard authentication was superseded"))
               (if valid-p
                   (progn
                     (puthash
                      key stored
                      hermes-dashboard-transport--prompted-token-memory)
                     stored)
                 (hermes-dashboard-transport--prompt-session-token-async
                  base-url key cancel-setter owner-current-p))))
          (hermes-dashboard-transport--prompt-session-token-async
           base-url key cancel-setter owner-current-p)))))

(defun hermes-dashboard-transport--webapp-token (status)
  "Return the Webapp session token for STATUS or locally configured homes.
Prefer the `hermes_home' reported by STATUS, then `HERMES_HOME' and the
default `~/.hermes'."
  (let ((reported (and (listp status)
                       (hermes-transport--field status 'hermes_home))))
    (or (and (stringp reported)
             (not (string-empty-p (string-trim reported)))
             (hermes-dashboard-transport--webapp-token-file
              (expand-file-name "webapp/session-token"
                                (expand-file-name (string-trim reported)))))
        (hermes-dashboard-transport--webapp-session-token))))

(defun hermes-dashboard-transport--discover-token-async
    (base-url cancel-setter owner-current-p)
  "Discover BASE-URL's token under CANCEL-SETTER and OWNER-CURRENT-P.
Fall back to the local Hermes Webapp credential file when a Hermes 1.x
Webapp page deliberately withholds the token from its HTML."
  (let ((url (hermes-dashboard-transport--discovery-url base-url)))
    (unless (hermes-dashboard-transport--native-owner-current-p owner-current-p)
      (user-error "Dashboard authentication was superseded"))
    (hermes--promise-map
     (funcall hermes-dashboard-transport-http-request-async-function
              url :bootstrap t :method "GET"
              :headers '(("Cache-Control" . "no-store"))
              :cancel-setter cancel-setter)
     (lambda (response)
       (unless (hermes-dashboard-transport--native-owner-current-p owner-current-p)
         (user-error "Dashboard authentication was superseded"))
       (condition-case err
           (list :token (hermes-dashboard-transport--bootstrap-token response)
                 :kind 'discovered-token)
         (user-error
          (if (not (hermes-dashboard-transport--webapp-page-p response))
              (signal (car err) (cdr err))
            (hermes--promise-catch
             (hermes--promise-map
              (hermes-dashboard-transport--remote-status-async
               base-url cancel-setter)
              (lambda (status)
                (unless (hermes-dashboard-transport--native-owner-current-p
                         owner-current-p)
                  (user-error "Dashboard authentication was superseded"))
                (if-let* ((token (hermes-dashboard-transport--webapp-token
                                  status)))
                    (list :token token :kind 'discovered-token)
                  (hermes--promise-map
                   (hermes-dashboard-transport--prompted-session-token-async
                    base-url cancel-setter owner-current-p)
                   (lambda (token)
                     (unless
                         (hermes-dashboard-transport--native-owner-current-p
                          owner-current-p)
                       (user-error "Dashboard authentication was superseded"))
                     (if token
                         (list :token token :kind 'discovered-token)
                       (user-error
                        "Dashboard did not supply an ungated session token"))
                     )))))
             (lambda (_reason)
               (unless (hermes-dashboard-transport--native-owner-current-p
                        owner-current-p)
                 (user-error "Dashboard authentication was superseded"))
               (if-let* ((token
                          (hermes-dashboard-transport--webapp-session-token)))
                   (list :token token :kind 'discovered-token)
                 (hermes--promise-map
                  (hermes-dashboard-transport--prompted-session-token-async
                   base-url cancel-setter owner-current-p)
                  (lambda (token)
                    (unless (hermes-dashboard-transport--native-owner-current-p
                             owner-current-p)
                      (user-error "Dashboard authentication was superseded"))
                    (if token
                        (list :token token :kind 'discovered-token)
                      (signal (car err) (cdr err)))))))))))))))

(defun hermes-dashboard-transport--token-async
    (base-url token cancel-setter owner-current-p)
  "Resolve TOKEN for BASE-URL with CANCEL-SETTER and OWNER-CURRENT-P.
Only missing explicit credentials permit the loopback bootstrap handshake."
  (condition-case err
      (progn
        (unless (hermes-dashboard-transport--native-owner-current-p owner-current-p)
          (user-error "Dashboard authentication was superseded"))
        (let ((secret (hermes-dashboard-transport--remote-token-secret base-url token)))
          (unless (hermes-dashboard-transport--native-owner-current-p owner-current-p)
            (user-error "Dashboard authentication was superseded"))
          (hermes--promise-resolved
           (list :token secret :kind 'legacy-token))))
    (hermes-dashboard-token-missing
     (condition-case failure
         (hermes-dashboard-transport--discover-token-async
          base-url cancel-setter owner-current-p)
       (error (hermes--promise-rejected (error-message-string failure)))))
    (error (hermes--promise-rejected (error-message-string err)))))

(defun hermes-dashboard-transport--remote-token-secret (base-url &optional token)
  "Return legacy dashboard session token for BASE-URL, preferring TOKEN."
  (or (hermes-transport--non-empty-string token)
      (when-let* ((entry (hermes-dashboard-transport--auth-source-entry
                          base-url
                          :user "hermes-dashboard-token"
                          :port "hermes-dashboard-token"
                          :require '(:secret))))
        (hermes-transport--non-empty-string
         (hermes-dashboard-transport--auth-source-secret entry)))
      (hermes-transport--non-empty-string
       (getenv "HERMES_DASHBOARD_SESSION_TOKEN"))
      (signal 'hermes-dashboard-token-missing
              '("No Hermes dashboard session token found; add auth-source login hermes-dashboard-token with port hermes-dashboard-token, or set HERMES_DASHBOARD_SESSION_TOKEN for legacy token attach"))))

(defun hermes-dashboard-transport--remote-basic-credentials (base-url)
  "Return plist with username and password from auth-source for BASE-URL."
  (let* ((entry (hermes-dashboard-transport--auth-source-entry
                 base-url :port "hermes-dashboard-basic"
                 :require '(:user :secret)))
         (username (and entry (plist-get entry :user)))
         (password
          (and entry
               (condition-case nil
                   (hermes-dashboard-transport--auth-source-secret entry)
                 (error nil)))))
    (unless (and (stringp username) (not (string-empty-p username))
                 (stringp password) (not (string-empty-p password)))
      (user-error
       "No Hermes dashboard basic credentials found; add auth-source port hermes-dashboard-basic with login and password"))
    (list :username username :password password)))

(defun hermes-dashboard-transport--unsupported-remote-auth (base-url)
  "Signal an actionable unsupported gated auth error for BASE-URL."
  (user-error
   (concat "Hermes dashboard at %s requires gated auth, but this Emacs client "
           "currently supports native PKCE OAuth, basic/password gated "
           "dashboards, or legacy session tokens only; OAuth-only remote attach "
           "is not implemented without the native_pkce auth flow")
   base-url))

(defun hermes-dashboard-transport--remote-token-auth
    (host port base-url &optional token discovered)
  "Return token auth for HOST, PORT, BASE-URL, and TOKEN.
DISCOVERED marks an automatic credential that must be renewed on reconnect."
  (let* ((token (hermes-dashboard-transport--remote-token-secret base-url token))
         (url (hermes-dashboard-transport--websocket-url
               host port token base-url "token"))
         (redacted-url (hermes-dashboard-transport--redacted-websocket-url
                        host port base-url "token")))
    (list :token token :url url :redacted-url redacted-url
          :kind (if discovered 'discovered-token 'legacy-token)
          :reusable-p (not discovered) :secrets (list token))))

(defun hermes-dashboard-transport--basic-ticket-auth
    (host port base-url password cookies ticket-response)
  "Return ticket WebSocket auth plist built from TICKET-RESPONSE.
HOST, PORT, and BASE-URL build the URL; PASSWORD and COOKIES extend the
redacted secret list."
  (let ((ticket (hermes-transport--scalar-string
                 (hermes-transport--get (plist-get ticket-response :body)
                                        'ticket))))
    (unless (and ticket (not (string-empty-p ticket)))
      (user-error "Hermes dashboard did not return a WebSocket ticket"))
    (list :url (hermes-dashboard-transport--websocket-url
                host port ticket base-url "ticket")
          :redacted-url (hermes-dashboard-transport--redacted-websocket-url
                         host port base-url "ticket")
          :kind 'ticket :reusable-p nil
          :secrets (list password cookies ticket))))

(defun hermes-dashboard-transport--remote-basic-ticket-async
    (host port base-url password login-response &optional cancel-setter owner-current-p)
  "Return ticket auth for HOST, PORT, BASE-URL from LOGIN-RESPONSE cookies.
PASSWORD is redacted; CANCEL-SETTER and OWNER-CURRENT-P own deferred effects."
  (if (not (hermes-dashboard-transport--native-owner-current-p owner-current-p))
      (hermes--promise-rejected "Dashboard authentication was superseded")
    (let ((cookies (hermes-dashboard-transport--response-cookie-header login-response)))
      (if (not cookies)
          (hermes--promise-rejected
           "Hermes dashboard basic login did not return session cookies")
        (hermes--promise-map
         (hermes-dashboard-transport--http-json-async
          (hermes-dashboard-transport--api-url base-url "/api/auth/ws-ticket")
          :method "POST" :headers `(("Cookie" . ,cookies))
          :secrets (list password cookies) :cancel-setter cancel-setter)
         (lambda (ticket-response)
           (unless (hermes-dashboard-transport--native-owner-current-p owner-current-p)
             (user-error "Dashboard authentication was superseded"))
           (hermes-dashboard-transport--basic-ticket-auth
            host port base-url password cookies ticket-response)))))))

(defun hermes-dashboard-transport--remote-basic-auth-async
    (host port base-url status &optional credentials cancel-setter owner-current-p)
  "Return basic auth for HOST, PORT, BASE-URL and STATUS asynchronously.
CREDENTIALS optionally supplies validated credentials.  CANCEL-SETTER and
OWNER-CURRENT-P own credential selection and the login/ticket exchange."
  (condition-case err
      (progn
        (unless (hermes-dashboard-transport--native-owner-current-p owner-current-p)
          (user-error "Dashboard authentication was superseded"))
        (let* ((request (hermes-dashboard-transport--basic-login-request
                         base-url status credentials))
               (password (car (plist-get request :secrets))))
          (unless (hermes-dashboard-transport--native-owner-current-p owner-current-p)
            (user-error "Dashboard authentication was superseded"))
          (hermes--promise-then
           (hermes-dashboard-transport--http-json-request-async request cancel-setter)
           (lambda (login-response)
             (hermes-dashboard-transport--remote-basic-ticket-async
              host port base-url password login-response cancel-setter owner-current-p)))))
    (error (hermes--promise-rejected (error-message-string err)))))

(defun hermes-dashboard-transport--remote-token-auth-async
    (host port base-url &optional token cancel-setter owner-current-p)
  "Resolve WebSocket auth for HOST, PORT, BASE-URL and optional TOKEN.
CANCEL-SETTER and OWNER-CURRENT-P fence automatic loopback discovery."
  (hermes--promise-map
   (hermes-dashboard-transport--token-async
    base-url token cancel-setter owner-current-p)
   (lambda (credential)
     (hermes-dashboard-transport--remote-token-auth
      host port base-url (plist-get credential :token)
      (eq (plist-get credential :kind) 'discovered-token)))))

(defun hermes-dashboard-transport--remote-auth-async
    (host port base-url method &optional token interactive cancel-setter owner-current-p)
  "Return WebSocket auth for HOST, PORT, BASE-URL, METHOD and TOKEN.
INTERACTIVE permits native login.  CANCEL-SETTER owns exact cancellation;
OWNER-CURRENT-P guards every auth stage when non-nil."
  (cond
   ((not (memq method '(token basic native auto)))
    (hermes--promise-rejected
     (format "Unknown Hermes dashboard remote auth method: %S" method)))
   ((not (hermes-dashboard-transport--native-owner-current-p owner-current-p))
    (hermes--promise-rejected "Dashboard authentication was superseded"))
   (t
    (if (eq method 'token)
        (hermes-dashboard-transport--remote-token-auth-async
         host port base-url token cancel-setter owner-current-p)
      (hermes--promise-then
       (hermes-dashboard-transport--remote-status-async base-url cancel-setter)
       (lambda (status)
         (unless (hermes-dashboard-transport--native-owner-current-p owner-current-p)
           (user-error "Dashboard authentication was superseded"))
         (let ((selected (if (eq method 'auto)
                             (hermes-dashboard-transport--preferred-auto-auth base-url status)
                           method)))
           (unless (hermes-dashboard-transport--native-owner-current-p owner-current-p)
             (user-error "Dashboard authentication was superseded"))
           (pcase selected
             ('token (hermes-dashboard-transport--remote-token-auth-async
                      host port base-url token cancel-setter owner-current-p))
             ((or 'basic `(basic . ,_))
              (hermes-dashboard-transport--remote-basic-auth-async
               host port base-url status (and (consp selected) (cdr selected))
               cancel-setter owner-current-p))
             ('native (hermes-dashboard-transport--remote-native-auth-async
                       host port base-url status nil interactive cancel-setter owner-current-p))
             (_ (hermes-dashboard-transport--unsupported-remote-auth base-url))))))))))

(defun hermes-dashboard-transport--kanban-events-plist (auth since board)
  "Return the kanban events URL plist derived from AUTH for SINCE and BOARD.
AUTH is a (:url :redacted-url :secrets) plist; the events path is swapped onto
both URLs and SINCE/BOARD are appended as query parameters."
  (let* ((params `((since . ,since) (board . ,board)))
         (path hermes-dashboard-transport--kanban-events-path)
         (events-url (lambda (key)
                       (hermes-dashboard-transport--append-url-query
                        (hermes-dashboard-transport--swap-websocket-path
                         (plist-get auth key) path)
                        params))))
    (list :url (funcall events-url :url)
          :redacted-url (funcall events-url :redacted-url)
          :secrets (plist-get auth :secrets))))

(defun hermes-dashboard-transport--client-auth-plist (client)
  "Return reusable active socket auth from CLIENT, or nil.
Only explicitly reusable spawn, internal, and legacy-token credentials qualify."
  (when-let* (((hermes-dashboard-transport-client-credential-reusable-p client))
              ((memq (hermes-dashboard-transport-client-credential-kind client)
                     '(spawn internal legacy-token)))
              (url (hermes-dashboard-transport--client-websocket-url client)))
    (list :url url
          :redacted-url
          (or (hermes-dashboard-transport-client-redacted-websocket-url client)
              (hermes-dashboard-transport--client-redacted-websocket-url client))
          :secrets (hermes-dashboard-transport--client-secrets client)
          :kind (hermes-dashboard-transport-client-credential-kind client)
          :reusable-p t)))

(defun hermes-dashboard-transport--auth-plist-async (client)
  "Return a promise of a WebSocket auth (:url :redacted-url :secrets) plist.
When CLIENT already has a resolved WebSocket URL its credential is reused;
otherwise auth resolves against `hermes-dashboard-transport-url' exactly as
the chat client does."
  (if-let* ((auth (and client
                       (hermes-dashboard-transport--client-auth-plist client))))
      (hermes--promise-resolved auth)
    (let* ((target (and (not client)
                        (hermes-dashboard-transport--parse-url
                         hermes-dashboard-transport-url)))
           (host (or (plist-get target :host) "127.0.0.1"))
           (port (plist-get target :port))
           (remote-url (and (not (hermes-dashboard-transport--loopback-host-p host))
                            hermes-dashboard-transport-url))
           (host (or (and client
                          (hermes-dashboard-transport-client-host client))
                     host))
           (port (or (and client
                          (hermes-dashboard-transport-client-port client))
                     port))
           (base-url (or (and client
                              (hermes-dashboard-transport-client-base-url client))
                         (hermes-dashboard-transport--base-url host port remote-url)))
           (method (or (and client
                            (hermes-dashboard-transport-client-auth-method client))
                       hermes-dashboard-transport-remote-auth-method 'auto))
           (token (and client
                       (hermes-dashboard-transport-client-auth-token client))))
      (hermes-dashboard-transport--remote-auth-async
       host port base-url method token nil nil
       (and client (hermes-dashboard-transport--api-client-guard client nil))))))

(cl-defun hermes-dashboard-transport-kanban-events-url-async
    (&key since board client)
  "Return a promise of the kanban live-events WebSocket URL plist.
The plist is (:url :redacted-url :secrets).  When CLIENT already has a resolved
WebSocket URL it is reused; otherwise auth resolves against
`hermes-dashboard-transport-url' exactly as the chat client does.  The events
path is swapped onto the resolved URL -- the credential is never rebuilt -- and
SINCE and BOARD are appended as query parameters."
  (hermes--promise-map
   (hermes-dashboard-transport--auth-plist-async client)
   (lambda (auth)
     (hermes-dashboard-transport--kanban-events-plist auth since board))))

(cl-defun hermes-dashboard-transport-capability-url-async
    (&key client)
  "Return a promise of the capability provider WebSocket URL plist.
The plist is (:url :redacted-url :secrets).  When CLIENT already has a resolved
WebSocket URL it is reused; otherwise auth resolves against
`hermes-dashboard-transport-url' exactly as the chat client does.  The
capability provider uses the same `/api/ws' JSON-RPC endpoint as chat, so unlike
the kanban events tail no path swap is performed -- only the credential is
reused."
  (hermes-dashboard-transport--auth-plist-async client))

(provide 'hermes-dashboard-api)
;;; hermes-dashboard-api.el ends here
