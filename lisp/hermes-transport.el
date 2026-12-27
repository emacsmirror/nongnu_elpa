;;; hermes-transport.el --- Async Hermes transport  -*- lexical-binding: t; -*-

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

;; Pure event/model normalization for hermes-el: shared field accessors and
;; the normalize family that turn a raw gateway frame into an event plist.
;; No I/O lives here; the CLI fallback subprocess is `hermes-transport-cli'.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)

(defun hermes-transport--plist-p (object)
  "Return non-nil if OBJECT is a property list."
  (and (consp object) (keywordp (car object))))

(defun hermes-transport--alist-p (object)
  "Return non-nil if OBJECT is an association list."
  (and (consp object)
       (consp (car object))
       (let ((key (caar object)))
         (or (symbolp key) (stringp key)))))

(defun hermes-transport--object-p (object)
  "Return non-nil if OBJECT can hold named event fields."
  (or (hash-table-p object)
      (hermes-transport--plist-p object)
      (hermes-transport--alist-p object)))

(defun hermes-transport--event-list-p (object)
  "Return non-nil if OBJECT is a list of event objects."
  (and (consp object)
       (not (hermes-transport--object-p object))
       (cl-every #'hermes-transport--object-p object)))

(defun hermes-transport--key-name (key)
  "Return KEY's field name as a string."
  (cond
   ((keywordp key) (substring (symbol-name key) 1))
   ((symbolp key) (symbol-name key))
   ((stringp key) key)))

(defun hermes-transport--key-candidates (key)
  "Return likely field-key representations for KEY."
  (let ((name (hermes-transport--key-name key)))
    (when name
      (list key name (intern name) (intern (concat ":" name))))))

(defconst hermes-transport--missing (make-symbol "hermes-transport-missing")
  "Unique marker returned when an object has no value for a field key.")

(defun hermes-transport--member-value (object candidate)
  "Return OBJECT's value for the single CANDIDATE key.
OBJECT may be a hash table, plist, or alist.  Return
`hermes-transport--missing' when CANDIDATE is absent."
  (cond
   ((hash-table-p object)
    (gethash candidate object hermes-transport--missing))
   ((hermes-transport--plist-p object)
    (let ((tail (plist-member object candidate)))
      (if tail (cadr tail) hermes-transport--missing)))
   ((hermes-transport--alist-p object)
    (let ((cell (assoc candidate object)))
      (if cell (cdr cell) hermes-transport--missing)))
   (t hermes-transport--missing)))

(defun hermes-transport--get (object key)
  "Return OBJECT's value for KEY across plist, alist, or hash forms."
  (catch 'found
    (dolist (candidate (hermes-transport--key-candidates key))
      (let ((value (hermes-transport--member-value object candidate)))
        (unless (eq value hermes-transport--missing)
          (throw 'found value))))))

(defun hermes-transport-file-bytes (result max-bytes)
  "Return literal bytes from managed-file RESULT, bounded by MAX-BYTES.
Validate the size/data_url envelope and require canonical base64, as
emitted by the backend.  Bound the data URL before decoding.
Path identity, text decoding, and presentation remain caller-owned."
  (let ((size (hermes-transport--get result 'size))
        (url (hermes-transport--get result 'data_url)))
    (unless (and (natnump size) (<= size max-bytes)
                 (stringp url)
                 (<= (length url) (+ 1024 (* 4 (/ (+ size 2) 3))))
                 (string-match "\\`data:[^;,\n]*;base64,\\([A-Za-z0-9+/]*=*\\)\\'" url))
      (error "Invalid managed file response or exceeds %d-byte limit" max-bytes))
    (let* ((encoded (match-string 1 url))
           (bytes (base64-decode-string encoded)))
      (unless (and (= (length bytes) size)
                   (equal encoded (base64-encode-string bytes t)))
        (error "Managed file size or encoding mismatch"))
      bytes)))

(defun hermes-transport--get-any (object keys)
  "Return the first present value in OBJECT for KEYS."
  (catch 'found
    (dolist (key keys)
      (dolist (candidate (hermes-transport--key-candidates key))
        (let ((value (hermes-transport--member-value object candidate)))
          (unless (eq value hermes-transport--missing)
            (throw 'found value)))))))

(defun hermes-transport--scalar-string (value)
  "Return VALUE as a display string when VALUE is scalar."
  (cond
   ((null value) nil)
   ((stringp value) value)
   ((symbolp value) (symbol-name value))
   ((numberp value) (number-to-string value))))

(defun hermes-transport--field (object key)
  "Return OBJECT's KEY as a scalar string, or nil when absent."
  (hermes-transport--scalar-string (hermes-transport--get object key)))

(defun hermes-transport--display-field (object key)
  "Return OBJECT's KEY as a display string, or an empty string when absent."
  (or (hermes-transport--field object key) ""))

(defun hermes-transport--true-p (value)
  "Return non-nil for backend boolean VALUE equal to t or integer 1.
JSON true decodes as t; database-backed flags may use integer 1.
False, null, strings and other numbers are not true flags."
  (or (eq value t) (eql value 1)))

(defun hermes-transport--non-empty-string (value)
  "Return VALUE when it is a non-empty string, else nil."
  (and (stringp value) (not (string-empty-p value)) value))

(defun hermes-transport--display-string (value)
  "Return a readable display string for history VALUE, or nil.
Join structured content parts by line; a part without text shows its type."
  (cond
   ((null value) nil)
   ((hermes-transport--scalar-string value))
   ((vectorp value)
    (hermes-transport--display-string (append value nil)))
   ((and (listp value) (not (hermes-transport--object-p value)))
    (string-join
     (delq nil (mapcar (lambda (item)
                         (hermes-transport--non-empty-string
                          (hermes-transport--display-string item)))
                       value))
     "\n"))
   ((hermes-transport--object-p value)
    (or (hermes-transport--display-string
         (hermes-transport--get-any value '(text content output preview summary)))
        (let ((kind (hermes-transport--display-field value 'type)))
          (and (not (string-empty-p kind))
               (format "[%s]" kind)))
        (prin1-to-string value)))
   (value (format "%s" value))))

(defun hermes-transport-history-projection (message)
  "Return the display projection of history MESSAGE, or nil to hide it.
The backend may attach display_content, display_commentary and
display_reasoning; a present field wins even when empty or null, and an
absent one falls back to the raw fields.  Rows whose display_kind is
\"hidden\" are model-facing scaffolding and return nil.  Otherwise return
a plist: :content and :reasoning strings, and :commentary, a list of
public commentary strings."
  (unless (equal (hermes-transport--get message 'display_kind) "hidden")
    (let ((content (hermes-transport--get-any
                    message '(display_content text content context output)))
          (reasoning
           (if (hermes-transport--field-present-p message 'display_reasoning)
               (hermes-transport--get message 'display_reasoning)
             (hermes-transport--get-any
              message '(reasoning reasoning_content reasoning_details)))))
      (list :content (or (hermes-transport--display-string content) "")
            ;; Only the backend may authorize commentary: raw sidecars stay out.
            :commentary (delq nil (mapcar #'hermes-transport--non-blank-string
                                          (append (hermes-transport--get
                                                   message 'display_commentary)
                                                  nil)))
            :reasoning (or (hermes-transport--display-string reasoning) "")))))

(defun hermes-transport-row-id (value)
  "Return VALUE as a durable history row id, or nil.
Row ids are positive integers; anything else is not an address."
  (and (natnump value) (> value 0) value))

(defun hermes-transport-history-row-id (message)
  "Return the durable row id addressing user history MESSAGE, or nil.
Only plain user turns qualify: a projected row such as a skill invocation
displays text that differs from what the model saw, so resending it would
not reproduce the turn."
  (and (equal (hermes-transport--get message 'role) "user")
       (null (hermes-transport--get message 'display_kind))
       (not (hermes-transport--field-present-p message 'display_content))
       (hermes-transport-row-id (hermes-transport--get message 'row_id))))

(defun hermes-transport-history-text (projection)
  "Return the visible reply text of history PROJECTION.
Public commentary precedes the content as paragraphs unless it only
repeats the content."
  (let ((content (plist-get projection :content))
        (commentary (plist-get projection :commentary)))
    (if (or (null commentary)
            (equal (hermes-transport--collapse-space
                    (string-join commentary " "))
                   (hermes-transport--collapse-space content)))
        content
      (string-join (append commentary
                           (and (not (string-empty-p content)) (list content)))
                   "\n\n"))))

(defun hermes-transport--collapse-space (text)
  "Return TEXT trimmed, with each whitespace run made one space."
  (string-trim (replace-regexp-in-string "[ \t\n\r]+" " " (or text ""))))

(defun hermes-transport--non-blank-string (value)
  "Return VALUE trimmed when it is non-blank, else nil."
  (and (stringp value)
       (let ((trimmed (string-trim value)))
         (and (not (string-empty-p trimmed)) trimmed))))

(defun hermes-transport--event-name (raw event-name)
  "Return RAW's event name, preferring EVENT-NAME."
  (hermes-transport--scalar-string
   (or event-name
       (and (hermes-transport--object-p raw)
            (hermes-transport--get-any raw '(event type))))))

(defun hermes-transport--phase (event-name)
  "Return the trailing phase component of EVENT-NAME."
  (when event-name
    (car (last (split-string event-name "\\." t)))))

(defun hermes-transport--event-kind (event-name)
  "Return EVENT-NAME normalized for kind comparisons."
  (downcase (replace-regexp-in-string "[._-]" "" (or event-name ""))))

(defun hermes-transport--canonical-type (event-name raw)
  "Return the canonical event type for EVENT-NAME and RAW."
  (let ((name (downcase (or event-name "")))
        (kind (hermes-transport--event-kind event-name)))
    (cond
     ((member name '("delta" "message.delta" "assistant.delta"
                     "messagechunk" "message_chunk"
                     "response.output_text.delta"))
      'delta)
     ((member name '("done" "message.done" "messagestop" "message_stop"
                     "assistant.completed" "run.completed"
                     "response.output_text.done" "response.completed"))
      'done)
     ((member name '("error" "run.failed" "run.cancelled" "response.failed"))
      'error)
     ((member name '("status" "run.started" "message.start" "message_start"
                     "message.started" "message_started"
                     "response.created" "response.in_progress"
                     "gatewaynotice" "gateway_notice" "approval.request"
                     "subagent.start" "subagent.spawn_requested"
                     "subagent.complete"))
      'status)
     ((or (member name '("tool" "tool.started" "tool.completed" "tool.failed"
                         "hermes.tool.progress"
                         "subagent.tool"
                         "toolcallchunk" "tool_call_chunk"
                         "toolcallfinished" "tool_call_finished"))
          (member kind '("toolcallchunk" "toolcallfinished"))
          (and (member name '("response.output_item.added"
                              "response.output_item.done"))
               (let* ((item (hermes-transport--get raw 'item))
                      (kind (hermes-transport--scalar-string
                             (hermes-transport--get item 'type))))
                 (member kind '("function_call" "function_call_output")))))
      'tool)
     ((member name '("progress" "tool.progress" "subagent.progress"
                     "longtoolhint" "long_tool_hint"))
      'progress)
     ((member name '("commentary" "message.commentary" "reasoning.available"
                     "subagent.thinking"))
      'commentary)
     ((string= name "diff")
      'diff)
     ((string-prefix-p "subagent." name)
      'status)
     ((string-empty-p name)
      nil)
     (t 'unknown))))

(defun hermes-transport--put-common-fields (event raw event-name)
  "Return EVENT with common metadata copied from RAW and EVENT-NAME."
  (let ((name (hermes-transport--scalar-string event-name)))
    (when (and name
               (not (string-empty-p name))
               (or (hermes-transport--get raw 'event)
                   (string-match-p "\\." name)
                   (not (member (downcase name)
                                '("delta" "done" "error" "status" "tool"
                                  "progress" "commentary" "diff")))))
      (setq event (plist-put event :event name)))
    (dolist (field '((run_id . :run-id)
                     (session_id . :session-id)
                     (message_id . :message-id)
                     (subagent_id . :subagent-id)
                     (parent_id . :parent-id)
                     (child_session_id . :child-session-id)
                     (delegation_id . :delegation-id)
                     (seq . :seq)
                     (index . :index)
                     (task_index . :task-index)
                     (task_count . :task-count)
                     (tool_count . :tool-count)
                     (sequence_number . :seq)
                     (timestamp . :timestamp)
                     (ts . :timestamp)))
      (let ((value (hermes-transport--get raw (car field))))
        (when value
          (setq event (plist-put event (cdr field) value)))))
    event))

(defun hermes-transport--field-present-p (object key)
  "Return non-nil if OBJECT has KEY, even when its value is nil."
  (catch 'found
    (dolist (candidate (hermes-transport--key-candidates key))
      (unless (eq (hermes-transport--member-value object candidate)
                  hermes-transport--missing)
        (throw 'found t)))))

(defun hermes-transport--tool-event-status (raw item event-name)
  "Return normalized tool status for RAW, ITEM, and EVENT-NAME."
  (or (hermes-transport--scalar-string
       (or (hermes-transport--get raw 'status)
           (hermes-transport--get item 'status)))
      (pcase (hermes-transport--event-kind event-name)
        ((or "toolcallchunk" "subagenttool") "running")
        ("toolcallfinished"
         (if (and (hermes-transport--field-present-p raw 'ok)
                  (not (hermes-transport--get raw 'ok)))
             "failed"
           "completed"))
        (_ (hermes-transport--phase event-name)))))

(defun hermes-transport--content (raw)
  "Return RAW's primary text payload, or nil."
  (hermes-transport--scalar-string
   (hermes-transport--get-any raw '(content delta text output preview summary
                                            tool_preview))))

(defun hermes-transport--invalid-event (raw reason &optional event-name)
  "Return an error event for invalid RAW with REASON and EVENT-NAME."
  (let ((event (list :type 'error :content reason :raw raw)))
    (if event-name
        (plist-put event :event (hermes-transport--scalar-string event-name))
      event)))

(defun hermes-transport--normalize-delta (raw event-name)
  "Return RAW normalized as a delta EVENT-NAME."
  (plist-put
   (hermes-transport--put-common-fields (list :type 'delta) raw event-name)
   :content (or (hermes-transport--content raw) "")))

(defun hermes-transport--normalize-done (raw event-name)
  "Return RAW normalized as a done EVENT-NAME."
  (let ((event (hermes-transport--put-common-fields
                (list :type 'done) raw event-name))
        (content (hermes-transport--content raw)))
    (if content
        (plist-put event :content content)
      event)))

(defun hermes-transport--normalize-error (raw event-name)
  "Return RAW normalized as an error EVENT-NAME."
  (let* ((error-data (hermes-transport--get raw 'error))
         (response (hermes-transport--get raw 'response))
         (response-error (and (hermes-transport--object-p response)
                              (hermes-transport--get response 'error)))
         (content (or (hermes-transport--content raw)
                      (hermes-transport--scalar-string
                       (hermes-transport--get raw 'message))
                      (and (hermes-transport--object-p error-data)
                           (or (hermes-transport--content error-data)
                               (hermes-transport--scalar-string
                                (hermes-transport--get error-data 'message))))
                      (and (hermes-transport--object-p response-error)
                           (or (hermes-transport--content response-error)
                               (hermes-transport--scalar-string
                                (hermes-transport--get response-error 'message))))
                      (hermes-transport--scalar-string error-data)
                      "Hermes transport error")))
    (plist-put
     (hermes-transport--put-common-fields (list :type 'error) raw event-name)
     :content content)))

(defun hermes-transport--normalize-status (raw event-name)
  "Return RAW normalized as a status EVENT-NAME."
  (let* ((event (hermes-transport--put-common-fields
                 (list :type 'status) raw event-name))
         (status (or (hermes-transport--scalar-string
                      (hermes-transport--get raw 'status))
                     (pcase (downcase (or event-name ""))
                       ((or "message.start" "message_start"
                            "message.started" "message_started")
                        "started")
                       (_ (hermes-transport--phase event-name)))))
         (content (hermes-transport--content raw)))
    (when status
      (setq event (plist-put event :status status)))
    (when content
      (setq event (plist-put event :content content)))
    event))

(defun hermes-transport--put-present-fields (event pairs)
  "Return EVENT with each (KEY . VALUE) of PAIRS set when VALUE is non-nil."
  (dolist (pair pairs event)
    (when (cdr pair)
      (setq event (plist-put event (car pair) (cdr pair))))))

(defun hermes-transport--normalize-progress (raw event-name)
  "Return RAW normalized as a progress EVENT-NAME."
  (hermes-transport--put-present-fields
   (hermes-transport--put-common-fields (list :type 'progress) raw event-name)
   (list (cons :name (hermes-transport--scalar-string
                      (hermes-transport--get-any raw '(tool_name tool name kind))))
         (cons :content (hermes-transport--content raw))
         (cons :progress (hermes-transport--get raw 'progress)))))

(defun hermes-transport--normalize-tool (raw event-name)
  "Return RAW normalized as a tool EVENT-NAME."
  (let* ((item (or (hermes-transport--get raw 'item) raw))
         (event (hermes-transport--put-common-fields
                 (list :type 'tool) raw event-name))
         (name (hermes-transport--scalar-string
                (or (hermes-transport--get-any raw '(tool_name tool name))
                    (hermes-transport--get item 'name))))
         (status (hermes-transport--tool-event-status raw item event-name))
         (preview (or (hermes-transport--content raw)
                      (hermes-transport--content item)
                      (hermes-transport--scalar-string
                       (hermes-transport--get raw 'label))))
         (args (or (hermes-transport--get raw 'args)
                   (hermes-transport--get raw 'arguments)
                   (hermes-transport--get item 'arguments)))
         (duration (hermes-transport--get raw 'duration))
         (error-value (hermes-transport--get raw 'error))
         (tool-call-id (hermes-transport--get-any
                        raw '(toolCallId tool_call_id call_id)))
         (emoji (hermes-transport--get raw 'emoji)))
    (hermes-transport--put-present-fields
     event
     (list (cons :name name) (cons :status status) (cons :preview preview)
           (cons :args args) (cons :duration duration)
           (cons :error error-value) (cons :tool-call-id tool-call-id)
           (cons :emoji emoji)))))

(defun hermes-transport--normalize-commentary (raw event-name)
  "Return RAW normalized as a commentary EVENT-NAME."
  (plist-put
   (hermes-transport--put-common-fields (list :type 'commentary) raw event-name)
   :content (or (hermes-transport--content raw) "")))

(defun hermes-transport--normalize-diff (raw event-name)
  "Return RAW normalized as an optional diff EVENT-NAME."
  (plist-put
   (hermes-transport--put-common-fields (list :type 'diff) raw event-name)
   :content (or (hermes-transport--content raw) "")))

(defun hermes-transport--normalize-unknown (raw event-name)
  "Return RAW normalized as an unknown EVENT-NAME."
  (plist-put
   (hermes-transport--put-common-fields (list :type 'unknown) raw event-name)
   :raw raw))

(defun hermes-transport-normalize-event (raw &optional event-name)
  "Normalize RAW transport data into a plist event.
EVENT-NAME supplies an SSE event name when RAW came from an `event:' line."
  (cond
   ((stringp raw)
    (car (hermes-transport-parse-events raw event-name)))
   ((hermes-transport--object-p raw)
    (let* ((name (hermes-transport--event-name raw event-name))
           (type (hermes-transport--canonical-type name raw)))
      (pcase type
        ('delta (hermes-transport--normalize-delta raw name))
        ('done (hermes-transport--normalize-done raw name))
        ('error (hermes-transport--normalize-error raw name))
        ('status (hermes-transport--normalize-status raw name))
        ('progress (hermes-transport--normalize-progress raw name))
        ('tool (hermes-transport--normalize-tool raw name))
        ('commentary (hermes-transport--normalize-commentary raw name))
        ('diff (hermes-transport--normalize-diff raw name))
        ('unknown (hermes-transport--normalize-unknown raw name))
        (_ (hermes-transport--invalid-event
            raw "Invalid Hermes transport event" name)))))
   (t
    (hermes-transport--invalid-event
     raw "Invalid Hermes transport event" event-name))))

(defun hermes-transport-json-parse (string)
  "Parse STRING as JSON with the shared alist/list option set.
Legacy responses and events use this representation.  Inventory callers
can opt into `hermes-transport-json-parse-lossless' at request registration."
  (json-parse-string string
                     :object-type 'alist
                     :array-type 'list
                     :null-object nil
                     :false-object nil))

(defun hermes-transport-json-parse-lossless (string)
  "Parse STRING as JSON without conflating empty collections, null or false.
Return objects as hash tables, arrays as vectors, null as `:json-null',
false as `:json-false', and other scalar values unchanged."
  (json-parse-string string
                     :object-type 'hash-table
                     :array-type 'array
                     :null-object :json-null
                     :false-object :json-false))

(defun hermes-transport--json-read (string)
  "Parse STRING as JSON and return (t . VALUE), or nil on failure."
  (condition-case nil
      (cons t (hermes-transport-json-parse string))
    (error nil)))

(defun hermes-transport--structured-json-looking-p (string)
  "Return non-nil if STRING is shaped like structured event JSON."
  (and (string-match-p "\\`[[:space:]]*[{[]" string)
       (string-match-p "\"\\(?:event\\|type\\)\"" string)))

(defun hermes-transport--events-from-value (value &optional event-name raw-text)
  "Return normalized events from VALUE, EVENT-NAME, and RAW-TEXT."
  (cond
   ((hermes-transport--event-list-p value)
    (apply #'append
           (mapcar (lambda (event)
                     (hermes-transport--events-from-value event event-name))
                   value)))
   ((hermes-transport--object-p value)
    (if (or event-name
            (hermes-transport--get-any value '(event type)))
        (list (hermes-transport-normalize-event value event-name))
      (list (list :type 'delta :content (or raw-text "")))))
   (event-name
    (list (hermes-transport-normalize-event
           (list :event event-name :content value) event-name)))
   (raw-text
    (list (list :type 'delta :content raw-text)))
   (t
    (list (hermes-transport--invalid-event
           value "Invalid Hermes transport event" event-name)))))

(defun hermes-transport--sse-line-value (line prefix)
  "Return LINE's value after PREFIX, removing one optional space."
  (when (string-prefix-p prefix line)
    (let ((value (substring line (length prefix))))
      (if (string-prefix-p " " value)
          (substring value 1)
        value))))

(defun hermes-transport--parse-sse-frame (frame)
  "Return normalized events parsed from one SSE FRAME."
  (let (event data-lines)
    (dolist (line (split-string frame "\n"))
      (cond
       ((string-prefix-p ":" line) nil)
       ((string-prefix-p "event:" line)
        (setq event (hermes-transport--sse-line-value line "event:")))
       ((string-prefix-p "data:" line)
        (push (hermes-transport--sse-line-value line "data:") data-lines))))
    (when data-lines
      (let* ((data (string-join (nreverse data-lines) "\n"))
             (parsed (hermes-transport--json-read data)))
        (cond
         ((string= (string-trim data) "[DONE]")
          (list '(:type done)))
         (parsed
          (hermes-transport--events-from-value (cdr parsed) event data))
         (event
          (hermes-transport--events-from-value data event data))
         (t
          (list (hermes-transport--invalid-event
                 data "Invalid Hermes SSE event data" event))))))))

(defun hermes-transport--sse-stream-p (string)
  "Return non-nil if STRING begins with server-sent event syntax."
  (string-match-p "\\`[[:space:]\n\r]*\\(?::\\|event:\\|data:\\)" string))

(defun hermes-transport--parse-sse-events (string)
  "Return normalized events parsed from SSE STRING, or nil."
  (when (hermes-transport--sse-stream-p string)
    (mapcan #'hermes-transport--parse-sse-frame
            (split-string (replace-regexp-in-string "\r\n?" "\n" string)
                          "\n\n" t))))

(defun hermes-transport-parse-events (raw &optional event-name)
  "Parse RAW transport data and return normalized plist events.
EVENT-NAME supplies an explicit SSE event name when RAW is a data payload.
RAW may be a plist/alist/hash event, a list of events, JSON/SSE text, or plain
assistant text.  Plain text is returned as one `delta' event unless EVENT-NAME
names a structured event type."
  (cond
   ((stringp raw)
    (if (hermes-transport--sse-stream-p raw)
        (hermes-transport--parse-sse-events raw)
      (let ((parsed (hermes-transport--json-read raw)))
        (cond
         (parsed
          (hermes-transport--events-from-value (cdr parsed) event-name raw))
         ((hermes-transport--structured-json-looking-p raw)
          (list (hermes-transport--invalid-event
                 raw "Invalid Hermes transport JSON" event-name)))
         (event-name
          (hermes-transport--events-from-value raw event-name raw))
         (t
          (list (list :type 'delta :content raw)))))))
   ((hermes-transport--event-list-p raw)
    (apply #'append
           (mapcar (lambda (event)
                     (hermes-transport-parse-events event event-name))
                   raw)))
   ((hermes-transport--object-p raw)
    (list (hermes-transport-normalize-event raw event-name)))
   (t
    (list (hermes-transport--invalid-event
           raw "Invalid Hermes transport event" event-name)))))

(defun hermes-transport--emit (callback raw &optional event-name)
  "Normalize RAW/EVENT-NAME and invoke CALLBACK for each event."
  (dolist (event (hermes-transport-parse-events raw event-name))
    (funcall callback event)))

;;; Dashboard frame normalization

;; Pure JSON-RPC frame -> event helpers for the dashboard gateway.  They
;; moved here from hermes-dashboard-transport.el and keep their historical
;; `hermes-dashboard-transport--' prefix so callers and tests stay stable.

(defun hermes-dashboard-transport--frame-id (frame)
  "Return FRAME's JSON-RPC id as a string, or nil."
  (hermes-transport--scalar-string (hermes-transport--get frame 'id)))

(defun hermes-dashboard-transport--frame-kind (frame)
  "Return FRAME kind: request, response, error-response, event, or unknown."
  (cond
   ((and (hermes-transport--field-present-p frame 'id)
         (stringp (hermes-transport--get frame 'method)))
    'request)
   ((and (hermes-dashboard-transport--frame-id frame)
         (hermes-transport--get frame 'error))
    'error-response)
   ((hermes-dashboard-transport--frame-id frame) 'response)
   ((equal (hermes-transport--get frame 'method) "event") 'event)
   (t 'unknown)))

(defun hermes-dashboard-transport--response-error-message (frame)
  "Return JSON-RPC error message from FRAME."
  (let ((error (hermes-transport--get frame 'error)))
    (or (and (hermes-transport--object-p error)
             (hermes-transport--scalar-string
              (hermes-transport--get error 'message)))
        (hermes-transport--scalar-string error)
        "Hermes dashboard request failed")))

(defun hermes-dashboard-transport--response-error-code (frame)
  "Return JSON-RPC error code from FRAME, if present."
  (let ((error (hermes-transport--get frame 'error)))
    (and (hermes-transport--object-p error)
         (hermes-transport--get error 'code))))

(defun hermes-dashboard-transport--payload-text (payload)
  "Return PAYLOAD's best display text, or nil."
  (hermes-transport--scalar-string
   (hermes-transport--get-any payload
                              '(text rendered content delta message context
                                     question prompt description command env_var
                                     summary result_text result preview))))

(defun hermes-dashboard-transport--event-base (type params payload)
  "Return base event plist for TYPE, PARAMS, and PAYLOAD."
  (let ((event (list :event type))
        (session-id (hermes-transport--get params 'session_id)))
    (when session-id
      (setq event (plist-put event :session-id session-id)))
    (when-let* ((request-id (hermes-transport--get payload 'request_id)))
      (setq event (plist-put event :request-id request-id)))
    event))

(defun hermes-dashboard-transport--status-event (type params payload status content)
  "Return a status event for TYPE, PARAMS, PAYLOAD, STATUS, and CONTENT."
  (let ((event (plist-put
                (hermes-dashboard-transport--event-base type params payload)
                :type 'status)))
    (when status
      (setq event (plist-put event :status status)))
    (when content
      (setq event (plist-put event :content content)))
    event))

(defun hermes-dashboard-transport--background-complete-event (type params payload)
  "Return a `background' event for `background.complete' TYPE/PARAMS/PAYLOAD.
The event carries the originating `:task-id' and the agent's full response as
`:content', so the chat layer can pair it with the launching task and render a
persistent result entry instead of a transient status line."
  (let ((event (plist-put
                (hermes-dashboard-transport--event-base type params payload)
                :type 'background))
        (task-id (hermes-transport--scalar-string
                  (hermes-transport--get payload 'task_id)))
        (content (hermes-dashboard-transport--payload-text payload)))
    (when task-id
      (setq event (plist-put event :task-id task-id)))
    (plist-put event :content (or content ""))))

(defun hermes-dashboard-transport--tool-event (type params payload status)
  "Return a tool event for TYPE, PARAMS, PAYLOAD, and STATUS."
  (let ((event (plist-put
                (hermes-dashboard-transport--event-base type params payload)
                :type 'tool))
        (preview (hermes-dashboard-transport--payload-text payload)))
    (dolist (field '((tool_id . :tool-call-id) (name . :name)
                     (args . :args) (args_text . :args)
                     (context . :context) (summary . :summary)
                     (result_text . :result-text) (result . :result)
                     (duration_s . :duration) (duration . :duration)))
      (when-let* ((value (hermes-transport--get payload (car field))))
        (setq event (plist-put event (cdr field) value))))
    (when preview
      (setq event (plist-put event :preview preview)))
    (plist-put event :status status)))

(defun hermes-dashboard-transport--inline-diff-event (type params payload)
  "Return a normalized inline diff event for TYPE/PARAMS/PAYLOAD, if any."
  (when-let* ((content (hermes-transport--scalar-string
			(hermes-transport--get payload 'inline_diff))))
    (plist-put
     (plist-put (hermes-dashboard-transport--event-base type params payload)
                :type 'diff)
     :content content)))

(defun hermes-transport--todo-item (item)
  "Return one validated todo ITEM as plain data, or nil."
  (let ((id (hermes-transport--get item 'id))
        (content (hermes-transport--get item 'content))
        (status (hermes-transport--get item 'status))
        (parent (hermes-transport--get item 'parent)))
    (when (and (stringp id) (not (string-empty-p id))
               (stringp content) (not (string-empty-p content))
               (member status '("pending" "in_progress" "completed" "cancelled")))
      (list :id id :content content :status status
            :parent (and (stringp parent) parent)))))

(defun hermes-transport--todo-snapshot (value)
  "Return a validated full todo snapshot from structured VALUE, or nil.
Accept JSON result strings, never tool arguments or presentation prose.
Reject a malformed list atomically, including malformed explicit revisions."
  (let* ((object (if (stringp value)
                     (condition-case nil
                         (hermes-transport-json-parse-lossless value)
                       (error nil))
                   value))
         (todos (hermes-transport--get object 'todos))
         (revision (hermes-transport--get object 'revision))
         (revision-p (hermes-transport--field-present-p object 'revision))
         (items (and (or (vectorp todos) (consp todos))
                     (mapcar #'hermes-transport--todo-item todos))))
    (when (and (not (hermes-transport--get object 'error))
               (not (memq (hermes-transport--get object 'success) '(:false :json-false)))
               (or (vectorp todos) (consp todos))
               (cl-every #'identity items)
               (= (length items) (length (delete-dups
                                          (mapcar (lambda (item) (plist-get item :id)) items))))
               (or (not revision-p) (and (integerp revision) (>= revision 0))))
      (list :items items :revision revision))))

(defun hermes-dashboard-transport--todo-event (type params payload)
  "Return a full todo event from TYPE, PARAMS and PAYLOAD, or nil."
  (when-let* ((snapshot (hermes-transport--todo-snapshot payload)))
    (append (hermes-dashboard-transport--event-base type params payload)
            (list :type 'todo :snapshot snapshot))))

(defun hermes-dashboard-transport--tool-complete-events (type params payload)
  "Return normalized `tool.complete' events for TYPE/PARAMS/PAYLOAD."
  (let ((events (delq nil
                      (list (hermes-dashboard-transport--tool-event
                             type params payload "completed")
                            (when (member (hermes-transport--get payload 'name)
                                          '("todo_list" "todo"))
                              (hermes-dashboard-transport--todo-event
                               type params
                               (if (hermes-transport--field-present-p payload 'todos)
                                   payload
                                 (hermes-transport--get payload 'result))))))))
    (if-let* ((diff (hermes-dashboard-transport--inline-diff-event
                     type params payload)))
        (append events (list diff))
      events)))

(defun hermes-dashboard-transport--payload-event (type params payload kind)
  "Return a single transport event of KIND for TYPE/PARAMS/PAYLOAD."
  (let ((event (plist-put
                (hermes-dashboard-transport--event-base type params payload)
                :type kind))
        (content (hermes-dashboard-transport--payload-text payload)))
    (if content
        (plist-put event :content content)
      event)))

(defun hermes-dashboard-transport--message-complete-kind (payload)
  "Return the transport kind for a `message.complete' PAYLOAD."
  (let ((status (downcase
                 (or (hermes-transport--scalar-string
                      (hermes-transport--get payload 'status))
                     "complete"))))
    (if (member status '("complete" "completed" "done" "success" "ok"))
        'done
      'error)))

(defun hermes-dashboard-transport--usage-plist (payload)
  "Return an :input/:output token usage plist from PAYLOAD's usage, or nil.
The backend nests per-turn token counts under PAYLOAD's `usage' object, like
`hermes-dashboard-transport--context-plist' reads the context fields.  Only
positive token counts are reported, so an empty turn shows no gauge."
  (let* ((usage (hermes-transport--get payload 'usage))
         (input (hermes-transport--get usage 'input))
         (output (hermes-transport--get usage 'output)))
    (and (or (and (numberp input) (> input 0))
             (and (numberp output) (> output 0)))
         (list :input input :output output))))

(defun hermes-dashboard-transport--context-plist (payload)
  "Return a context-window plist from PAYLOAD's usage, or nil.
The plist holds :used, :max, and :percent for the model's context window."
  (when-let* ((usage (hermes-transport--get payload 'usage))
              (max (hermes-transport--get usage 'context_max))
              ((and (numberp max) (> max 0))))
    (list :used (or (hermes-transport--get usage 'context_used) 0)
          :max max
          :percent (or (hermes-transport--get usage 'context_percent) 0))))

(defun hermes-transport--explicit-false-p (object key)
  "Return non-nil when OBJECT carries KEY as an explicit JSON false or null."
  (and (hermes-transport--field-present-p object key)
       (memq (hermes-transport--get object key) '(nil :json-false :json-null))
       t))

(defun hermes-transport--string-fields (object fields)
  "Return a plist of OBJECT's string FIELDS.
FIELDS is a list of (WIRE-KEY . PROPERTY) pairs.  Each PROPERTY maps to
the non-empty string value, or nil when absent, empty or not a string."
  (cl-loop for (key . property) in fields
           append (list property (hermes-transport--non-empty-string
                                  (hermes-transport--get object key)))))

(defun hermes-transport-error-surface (value)
  "Return the advisory `error_surface' VALUE as a plist, or nil.
Require an object with a non-empty string `layer'.  A missing `code'
reads as \"unknown\".  `:retryable' is nil only for an explicit false,
as the released clients read it."
  (when-let* (((hermes-transport--object-p value))
              (layer (hermes-transport--non-empty-string
                      (hermes-transport--get value 'layer))))
    (append
     (list :layer layer
           :code (or (hermes-transport--non-empty-string
                      (hermes-transport--get value 'code))
                     "unknown")
           :retryable (not (hermes-transport--explicit-false-p
                            value 'retryable)))
     (hermes-transport--string-fields
      value '((provider . :provider) (provider_label . :provider-label)
              (model . :model) (message . :message))))))

(defun hermes-transport-billing-block (value)
  "Return the billing-wall VALUE as a plist, or nil when not an object.
Keep `billing_url' as `:url' only when it is an absolute http(s) URL, so a
recovery link never opens anything else."
  (when (hermes-transport--object-p value)
    (let ((url (hermes-transport--non-empty-string
                (hermes-transport--get value 'billing_url))))
      (append
       (hermes-transport--string-fields
        value '((provider . :provider) (provider_label . :provider-label)
                (model . :model) (message . :message)))
       (list :url (and url (string-match-p "\\`https?://[^[:space:]]+\\'" url)
                       url)
             :nous (eq (hermes-transport--get value 'is_nous) t))))))

(defun hermes-transport-turn-failure (payload)
  "Return the structured failure facts of a failed turn PAYLOAD, or nil.
Present only when the backend sent a well-formed `error_surface' or
`billing' object; plain failures return nil and keep their ordinary
rendering.  The plist holds `:surface' and `:billing', plus, when present,
`:reason' (`failure_reason'), `:detail' (the raw `error' text) and
`:partial-text' (the retained reply text of a `partial' turn)."
  (let ((surface (hermes-transport-error-surface
                  (hermes-transport--get payload 'error_surface)))
        (billing (hermes-transport-billing-block
                  (hermes-transport--get payload 'billing))))
    (when (or surface billing)
      (let ((reason (hermes-transport--non-empty-string
                     (hermes-transport--get payload 'failure_reason)))
            (detail (hermes-transport--non-empty-string
                     (hermes-transport--get payload 'error)))
            (partial (and (eq (hermes-transport--get payload 'partial) t)
                          (hermes-transport--non-empty-string
                           (hermes-transport--get payload 'text)))))
        (append (list :surface surface :billing billing)
                (and reason (list :reason reason))
                (and detail (list :detail detail))
                (and partial (list :partial-text partial)))))))

(defun hermes-transport-retained-turn-failure (inflight)
  "Return the failed turn retained in a `session.resume' INFLIGHT, or nil.
The backend keeps a failed turn replayable until the next one starts; its
snapshot then carries a non-blank `error'.  Return a plist of `:user'
\(the prompt), `:partial-text' (the retained reply), `:error' (the raw
error text) and `:failure', the structured failure when a well-formed
`error_surface' is present.  A resume carries no billing descriptor."
  (when-let* (((hermes-transport--object-p inflight))
              (error (hermes-transport--non-blank-string
                      (hermes-transport--get inflight 'error))))
    (let ((surface (hermes-transport-error-surface
                    (hermes-transport--get inflight 'error_surface))))
      (list :user (hermes-transport--non-blank-string
                   (hermes-transport--get inflight 'user))
            :partial-text (hermes-transport--non-blank-string
                           (hermes-transport--get inflight 'assistant))
            :error error
            :failure (and surface
                          (list :surface surface :billing nil
                                :detail error))))))

(defun hermes-dashboard-transport--message-complete-event (type params payload)
  "Return a normalized `message.complete' event for TYPE/PARAMS/PAYLOAD.
The :final-text field preserves literal text when PAYLOAD has no error."
  (let* ((status (hermes-transport--scalar-string
                  (hermes-transport--get payload 'status)))
         (usage (hermes-dashboard-transport--usage-plist payload))
         (context (hermes-dashboard-transport--context-plist payload))
         (warning (hermes-transport--non-empty-string
                   (hermes-transport--get payload 'warning)))
         (event (hermes-dashboard-transport--payload-event
                 type params payload
                 (hermes-dashboard-transport--message-complete-kind payload))))
    ;; Headless consumers need literal final text, not scalar display coercion.
    (when (and (stringp (hermes-transport--get payload 'text))
               (not (hermes-transport--get payload 'error)))
      (setq event (plist-put event :final-text
                             (hermes-transport--get payload 'text))))
    (when usage (setq event (plist-put event :usage usage)))
    (when context (setq event (plist-put event :context context)))
    (when status (setq event (plist-put event :status status)))
    (when warning (setq event (plist-put event :warning warning)))
    (when (hermes-transport--get payload 'response_previewed)
      (setq event (plist-put event :response-previewed t)))
    (when (eq (hermes-transport--get payload 'response_transformed) t)
      (setq event (plist-put event :response-transformed t)))
    (when-let* (((eq (plist-get event :type) 'error))
                (failure (hermes-transport-turn-failure payload)))
      (setq event (plist-put event :failure failure)))
    ;; The receipt names the committed user row that opened this turn.
    (when-let* ((row (hermes-transport-row-id
                      (hermes-transport--get
                       (hermes-transport--get payload 'persisted_turn)
                       'user_row_id))))
      (setq event (plist-put event :user-row-id row)))
    event))

(defun hermes-dashboard-transport--message-interim-event (type params payload)
  "Return a normalized `message.interim' event for TYPE/PARAMS/PAYLOAD."
  (let ((event (hermes-dashboard-transport--payload-event
                type params payload 'interim)))
    (when (hermes-transport--get payload 'already_streamed)
      (setq event (plist-put event :already-streamed t)))
    event))

(defun hermes-dashboard-transport--prompt-title (prompt-type)
  "Return human title for PROMPT-TYPE."
  (pcase prompt-type
    ("approval" "Approval requested")
    ("clarify" "Clarification requested")
    ("sudo" "Sudo password requested")
    ("secret" "Secret requested")
    ("terminal" "Terminal read requested")
    (_ (format "%s requested" prompt-type))))

(defun hermes-dashboard-transport--clarify-answer-string (answer)
  "Return display string for a locked clarification ANSWER."
  (or (hermes-transport--scalar-string answer)
      (and (or (vectorp answer) (listp answer))
           (string-join
            (delq nil (mapcar #'hermes-transport--scalar-string
                              (append answer nil)))
            ", "))))

(defun hermes-dashboard-transport--clarify-question-content
    (question answers index)
  "Return display text for batch QUESTION with ANSWERS at INDEX."
  (let* ((text (hermes-transport--scalar-string
                (hermes-transport--get question 'question)))
         (qid (hermes-transport--scalar-string
               (hermes-transport--get question 'qid)))
         (choices (hermes-transport--get question 'choices))
         (items (and (or (vectorp choices) (listp choices))
                     (delq nil (mapcar #'hermes-transport--scalar-string
                                       (append choices nil)))))
         (answered (and qid
                        (hermes-transport--field-present-p answers qid)))
         (answer (and answered
                      (hermes-dashboard-transport--clarify-answer-string
                       (hermes-transport--get answers qid)))))
    (when text
      (string-join
       (append (list (format "%d. %s" index text))
               (and answered
                    (list (if (string-empty-p (or answer ""))
                              "   ✓ Answered"
                            (format "   ✓ Answered: %s" answer))))
               (mapcar (lambda (choice) (format "   - %s" choice)) items))
       "\n"))))

(defun hermes-dashboard-transport--batch-clarify-content (payload)
  "Return display text for PAYLOAD's batch clarification, or nil."
  (when-let* ((questions (hermes-transport--get payload 'questions))
              ((or (vectorp questions) (listp questions))))
    (let ((answers (hermes-transport--get payload 'answers)))
      (string-join
       (delq nil
             (cl-loop for question across (vconcat questions)
                      for index from 1
                      collect
                      (hermes-dashboard-transport--clarify-question-content
                       question answers index)))
       "\n"))))

(defun hermes-dashboard-transport--prompt-content (prompt-type payload)
  "Return redacted display content for PROMPT-TYPE and PAYLOAD."
  (let ((title (hermes-dashboard-transport--prompt-title prompt-type)))
    (pcase prompt-type
      ((or "vault.unlock_prompt" "vault.save_login" "vault.code")
       "Browser vault input requested")
      ("approval"
       (string-join
        (delq nil (list title
                        (hermes-transport--scalar-string
                         (hermes-transport--get payload 'description))
                        (hermes-transport--scalar-string
                         (hermes-transport--get payload 'command))))
        ": "))
      ("secret"
       (string-join
        (delq nil (list title
                        (hermes-transport--scalar-string
                         (hermes-transport--get payload 'prompt))
                        (hermes-transport--scalar-string
                         (hermes-transport--get payload 'env_var))))
        ": "))
      ("terminal"
       (let ((start (hermes-transport--get payload 'start))
             (count (hermes-transport--get payload 'count)))
         (if (or start count)
             (format "%s (start %s, count %s)" title
                     (or start "0") (or count "all"))
           title)))
      ("clarify"
       (or (hermes-dashboard-transport--batch-clarify-content payload)
           (hermes-dashboard-transport--payload-text payload)
           title))
      (_
       (or (hermes-dashboard-transport--payload-text payload) title)))))

(defun hermes-dashboard-transport--copy-prompt-fields (event payload)
  "Copy safe prompt request fields from PAYLOAD into EVENT."
  (dolist (field '((question . :question) (choices . :choices)
                   (questions . :questions) (answers . :answers)
                   (multi_select . :multi-select)
                   (prompt . :prompt) (env_var . :env-var)
                   (command . :command) (description . :description)
                   (pattern_key . :pattern-key)
                   (pattern_keys . :pattern-keys)
                   (start . :start) (count . :count)
                   (backend . :backend) (display_name . :display-name)
                   (origin . :origin) (site . :site) (hint . :hint)))
    (when-let* ((value (hermes-transport--get payload (car field))))
      (setq event (plist-put event (cdr field) value))))
  event)

(defun hermes-dashboard-transport--prompt-request-event (type params payload)
  "Return a redacted prompt request status event for TYPE/PARAMS/PAYLOAD."
  (let* ((prompt-type (if (string-prefix-p "vault." type)
                          (string-remove-suffix ".request" type)
                        (car (split-string type "\\." t))))
         (event (hermes-dashboard-transport--status-event
                 type params payload "requested"
                 (hermes-dashboard-transport--prompt-content
                  prompt-type payload))))
    (setq event (plist-put event :prompt-type prompt-type))
    (setq event (plist-put event :prompt-request-p t))
    (hermes-dashboard-transport--copy-prompt-fields event payload)))

(defun hermes-dashboard-transport--prompt-expire-event (type params payload)
  "Return an owned prompt expiry status event for TYPE/PARAMS/PAYLOAD."
  (let* ((prompt-type (car (split-string type "\\." t)))
         (event (hermes-dashboard-transport--status-event
                 type params payload "expired"
                 (format "%s request expired" (capitalize prompt-type)))))
    (setq event (plist-put event :prompt-type prompt-type))
    (plist-put event :prompt-expire-p t)))

(defun hermes-dashboard-transport--payload-object (payload)
  "Return PAYLOAD as an object suitable for normalization."
  (cond
   ((hermes-transport--object-p payload) payload)
   ((null payload) nil)
   (t `((content . ,payload)))))

(defun hermes-dashboard-transport--session-info-content (payload)
  "Return a compact display string for a `session.info' PAYLOAD."
  (let ((model (hermes-transport--scalar-string
                (hermes-transport--get payload 'model)))
        (provider (hermes-transport--scalar-string
                   (hermes-transport--get payload 'provider)))
        (warning (hermes-transport--scalar-string
                  (hermes-transport--get payload 'config_warning))))
    (string-join
     (delq nil
           (list (cond
                  ((and model provider)
                   (format "Session ready: %s via %s" model provider))
                  (model (format "Session ready: %s" model))
                  (provider (format "Session ready via %s" provider))
                  (t "Session ready"))
                 warning))
     " — ")))

(defun hermes-dashboard-transport--goal-plist (payload)
  "Return compact normalized goal data from PAYLOAD, or nil."
  (when-let* ((goal (hermes-transport--get payload 'goal)))
    (list :status (hermes-transport--scalar-string
                   (hermes-transport--get goal 'status))
          :running (eq (hermes-transport--get goal 'running) t)
          :turns-used (hermes-transport--get goal 'turns_used)
          :max-turns (hermes-transport--get goal 'max_turns))))

(defun hermes-dashboard-transport--session-info-event (type params payload)
  "Return a normalized `session.info' status event for TYPE/PARAMS/PAYLOAD.
Surface the session's model, profile (agent) name, and runtime flags --
reasoning effort, service tier, and approval bypass (yolo) -- so the
chat header can show them."
  (let* ((running-present
          (hermes-transport--field-present-p payload 'running))
         (running (eq (hermes-transport--get payload 'running) t))
         (event (hermes-dashboard-transport--status-event
                 type params payload (if running "running" "ready")
                 (hermes-dashboard-transport--session-info-content payload)))
        (model (hermes-transport--scalar-string
                (hermes-transport--get payload 'model)))
        (agent (hermes-transport--scalar-string
                (hermes-transport--get payload 'profile_name)))
        (cwd (hermes-transport--non-empty-string
              (hermes-transport--scalar-string
               (hermes-transport--get payload 'cwd))))
        (effort (hermes-transport--non-empty-string
                 (hermes-transport--scalar-string
                  (hermes-transport--get payload 'reasoning_effort))))
        (context (hermes-dashboard-transport--context-plist payload)))
    (when running-present
      (setq event (plist-put event :running running)))
    (when model (setq event (plist-put event :model model)))
    (when agent (setq event (plist-put event :agent-name agent)))
    (when cwd (setq event (plist-put event :cwd cwd)))
    (when effort (setq event (plist-put event :reasoning-effort effort)))
    (when (hermes-transport--field-present-p payload 'fast)
      (setq event (plist-put event :fast
                             (eq (hermes-transport--get payload 'fast) t))))
    (when (hermes-transport--field-present-p payload 'service_tier)
      (setq event (plist-put event :service-tier
                             (hermes-transport--scalar-string
                              (hermes-transport--get payload 'service_tier)))))
    (when (hermes-transport--field-present-p payload 'yolo)
      (setq event (plist-put event :yolo
                             (eq (hermes-transport--get payload 'yolo) t))))
    (when (hermes-transport--field-present-p payload 'goal)
      (setq event (plist-put event :goal
                             (hermes-dashboard-transport--goal-plist payload))))
    (when context (setq event (plist-put event :context context)))
    event))

(defun hermes-dashboard-transport--generic-event (type params payload)
  "Return generic normalized event for TYPE/PARAMS/PAYLOAD."
  (let* ((object (or (hermes-dashboard-transport--payload-object payload)
                     '((content))))
         (event (hermes-transport-normalize-event object type))
         (session-id (hermes-transport--get params 'session_id)))
    (when session-id
      (setq event (plist-put event :session-id session-id)))
    (list event)))

(defun hermes-dashboard-transport--tool-generating-event (type params payload)
  "Return a header-only `thinking' event for a `tool.generating' PAYLOAD.
TYPE and PARAMS supply event metadata.  The gateway emits `tool.generating'
once when the model starts streaming a tool call, before the authoritative
`tool.start'; surface it as transient header activity so a large tool payload
does not look like a frozen screen.  It is intentionally not a transcript
entry."
  (let ((event (plist-put
                (hermes-dashboard-transport--event-base type params payload)
                :type 'thinking))
        (name (hermes-transport--scalar-string
               (hermes-transport--get payload 'name))))
    (plist-put event :content
               (if name (format "Calling %s" name) "Calling tool"))))

(defun hermes-dashboard-transport--prettify-event-name (type)
  "Return a human label for gateway event TYPE, e.g. \"Background Complete\"."
  (let ((words (replace-regexp-in-string "[._]" " " (or type ""))))
    (if (string-empty-p words) "Event" (capitalize words))))

(defun hermes-dashboard-transport--display-fallback-event (type params payload)
  "Return a status or progress event for an unclassified TYPE/PARAMS/PAYLOAD.
The trailing phase of TYPE picks the channel and PAYLOAD's text -- or a label
derived from TYPE when it carries none -- is the body, so any event the gateway
adds still renders as a labelled line instead of an error."
  (let* ((kind (if (member (hermes-transport--phase type)
                           '("progress" "generating"))
                   'progress
                 'status))
         (text (hermes-dashboard-transport--payload-text payload))
         (event (plist-put
                 (hermes-dashboard-transport--event-base type params payload)
                 :type kind)))
    (when (eq kind 'status)
      (setq event (plist-put event :status "notification")))
    (plist-put event :content
               (or text (hermes-dashboard-transport--prettify-event-name type)))))

(defun hermes-dashboard-transport--generic-display-event (type params payload)
  "Return display events for an otherwise-unhandled TYPE/PARAMS/PAYLOAD.
Try the structured classifier first so `subagent.*' and SSE-style events keep
their rich typing; fall back to a labelled status/progress line for anything it
cannot classify, so a newly added gateway event renders instead of surfacing as
an Unknown error."
  (let ((event (car (hermes-dashboard-transport--generic-event
                     type params payload))))
    (if (and event (not (eq (plist-get event :type) 'unknown)))
        (list event)
      (list (hermes-dashboard-transport--display-fallback-event
             type params payload)))))

(defun hermes-dashboard-transport--normalize-activity-events (type params payload)
  "Return turn activity events for TYPE, PARAMS and PAYLOAD.
Delegate non-activity events to the notice and display fallback phase."
  (pcase type
    ("message.delta"
     (list (hermes-dashboard-transport--payload-event type params payload 'delta)))
    ("message.interim"
     (list (hermes-dashboard-transport--message-interim-event type params payload)))
    ("message.complete"
     (list (hermes-dashboard-transport--message-complete-event type params payload)))
    ("tool.start"
     (list (hermes-dashboard-transport--tool-event type params payload "running")))
    ("tool.complete"
     (hermes-dashboard-transport--tool-complete-events type params payload))
    ("todo.updated"
     (when-let* ((event (hermes-dashboard-transport--todo-event type params payload)))
       (list event)))
    ("tool.generating"
     (list (hermes-dashboard-transport--tool-generating-event type params payload)))
    ("reasoning.delta"
     (list (hermes-dashboard-transport--payload-event type params payload 'commentary)))
    ;; The spinner status is transient activity, not reasoning or transcript text.
    ("thinking.delta"
     (list (hermes-dashboard-transport--payload-event type params payload 'thinking)))
    (_ (hermes-dashboard-transport--normalize-notice-events type params payload))))

;;;; Session controls

(defconst hermes-transport--control-sections
  '((goal ("active" "paused" "done")
          (title . string) (status . string) (turns_used . integer)
          (max_turns . integer) (created_at . number) (updated_at . number)
          (paused_reason . string) (last_verdict . string)
          (last_reason . string) (subgoals . strings) (contract . contract)
          (gates . gates) (wait_barrier . barrier))
    (loop ("active" "paused" "done")
          (prompt . string) (status . string) (mode . string)
          (interval_seconds . number) (current_delay . number)
          (times . integer) (until . string) (max_ticks . integer)
          (ticks_fired . integer) (created_at . number)
          (last_fired_at . number) (next_due_at . number)
          (awaiting_response . boolean) (deferred_by_goal . boolean)
          (paused_reason . string) (last_stop_reason . string))
    (heartbeat ("active" "paused")
               (prompt . string) (status . string)
               (interval_seconds . number) (created_at . number)
               (last_fired_at . number) (fire_count . integer)))
  "Released `session.control' sections: statuses, then (FIELD . TYPE).")

(defun hermes-transport--control-key (field)
  "Return the Lisp keyword for snake_case wire FIELD."
  (intern (concat ":" (string-replace "_" "-" (symbol-name field)))))

(defun hermes-transport--control-plist (object specs)
  "Return OBJECT's SPECS fields as a plist, dropping ill-typed values.
SPECS is a list of (FIELD . TYPE)."
  (cl-loop for (field . type) in specs
           for value = (hermes-transport--control-value
                        type (hermes-transport--get object field))
           when value append (list (hermes-transport--control-key field) value)))

(defun hermes-transport--control-value (type value)
  "Return VALUE coerced to wire TYPE, or nil when it does not match."
  (pcase-exhaustive type
    ('string (hermes-transport--non-empty-string value))
    ('number (and (numberp value) value))
    ('integer (and (integerp value) value))
    ('boolean (eq value t))
    ('strings (and (listp value) (seq-filter #'stringp value)))
    ('contract (and (consp value)
                    (hermes-transport--control-plist
                     value '((outcome . string) (verification . string)
                             (constraints . string) (boundaries . string)
                             (stop_when . string)))))
    ('gates (and (listp value)
                 (mapcar (lambda (gate)
                           (hermes-transport--control-plist
                            gate '((command . string) (timeout_seconds . integer)
                                   (max_retries . integer) (attempts . integer)
                                   (last_exit_code . integer))))
                         (seq-filter #'consp value))))
    ('barrier (and (consp value)
                   (member (hermes-transport--get value 'type)
                           '("until" "session" "pid"))
                   (hermes-transport--control-plist
                    value '((type . string) (until_at . number)
                            (target . scalar) (reason . string)))))
    ('scalar (hermes-transport--scalar-string value))))

(defun hermes-transport-control-snapshot (object)
  "Normalize a released `session.control' snapshot OBJECT.
Return (:revision R :updated-at T :goal G :loop L :heartbeat H), where an
absent section is nil.  Return nil when OBJECT is malformed: a missing
section key or a section without a known status makes no claim at all.
The revision is an opaque content hash, empty when nothing is set."
  (when (and (consp object)
             (stringp (hermes-transport--get object 'revision))
             (seq-every-p (lambda (section)
                            (hermes-transport--field-present-p object (car section)))
                          hermes-transport--control-sections))
    (catch 'malformed
      (append
       (list :revision (hermes-transport--get object 'revision)
             :updated-at (or (hermes-transport--control-value
                              'number (hermes-transport--get object 'updated_at))
                             0))
       (cl-loop for (name statuses . specs) in hermes-transport--control-sections
                for raw = (hermes-transport--get object name)
                append (list (hermes-transport--control-key name)
                             (when raw
                               (unless (and (consp raw)
                                            (member (hermes-transport--get raw 'status)
                                                    statuses))
                                 (throw 'malformed nil))
                               (hermes-transport--control-plist raw specs))))))))

(defun hermes-dashboard-transport--control-event (type params payload)
  "Return a `session-control' event for TYPE, PARAMS and PAYLOAD, or nil."
  (when-let* ((control (hermes-transport-control-snapshot
                        (hermes-transport--get payload 'control))))
    (append (hermes-dashboard-transport--event-base type params payload)
            (list :type 'session-control :control control))))

(defun hermes-dashboard-transport--normalize-notice-events (type params payload)
  "Return notice or fallback display events for TYPE, PARAMS and PAYLOAD."
  (pcase type
    ;; Goal, loop and heartbeat snapshots are session state for the header
    ;; and the controls view, never transcript.
    ("session.control.update"
     (when-let* ((event (hermes-dashboard-transport--control-event
                         type params payload)))
       (list event)))
    ;; Voice and skin changes are client-UI concerns, not transcript content.
    ;; Usage ticks and title pushes are session bookkeeping the stock TUI
    ;; routes to its status bar, never transcript.
    ;; Agent terminal events feed the desktop's terminal tabs: output chunks
    ;; carry no text field, so they rendered as a bare label.  Process cards
    ;; already show the last line and the exit.
    ((or "voice.status" "voice.transcript" "skin.changed"
         "session.usage" "session.title"
         "agent.terminal.output" "terminal.close")
     nil)
    ("review.summary"
     (list (hermes-dashboard-transport--status-event
            type params payload "notification"
            (hermes-dashboard-transport--payload-text payload))))
    ;; Background completion is persistent content, not a transient status line.
    ((or "background.complete" "btw.complete")
     (list (hermes-dashboard-transport--background-complete-event type params payload)))
    ;; A keyed clear must not decay into an empty transcript line.
    ((or "notification.show" "notification.clear")
     (list (hermes-dashboard-transport--notification-event type params payload)))
    (_
     (if (and type (string-prefix-p "notification." type))
         (list (hermes-dashboard-transport--status-event
                type params payload "notification"
                (hermes-dashboard-transport--payload-text payload)))
       (hermes-dashboard-transport--generic-display-event type params payload)))))

(defun hermes-transport--connection-string (raw key)
  "Return RAW's nonempty string field KEY, or nil."
  (when-let* ((value (hermes-transport--get raw key))
              ((stringp value))
              ((not (string-empty-p value))))
    value))

(defun hermes-transport--connection-list (raw key)
  "Return RAW's array field KEY as a list, or the symbol `invalid'."
  (let ((value (hermes-transport--get raw key)))
    (cond ((vectorp value) (append value nil))
          ((listp value) value)
          (t 'invalid))))

(defun hermes-transport--connection-url (raw)
  "Return RAW's web authorization link, or nil for any other scheme."
  (when-let* ((url (hermes-transport--connection-string raw 'connect_url))
              ((string-match-p "\\`https?://[^[:space:]]+\\'" url)))
    url))

(defun hermes-transport--connection-needs (raw)
  "Return the credential labels RAW's install still needs.
Only fields the backend requires block an install; like the backend, treat
an omitted `required' as required.  Keep only each field's prompt or name;
defaults may be secret and the client never collects credentials."
  (let ((fields (hermes-transport--connection-list raw 'required_env)))
    (when (listp fields)
      (delq nil (mapcar (lambda (field)
                          (when (or (hermes-transport--get field 'required)
                                    (not (hermes-transport--field-present-p
                                          field 'required)))
                            (or (hermes-transport--connection-string
                                 field 'prompt)
                                (hermes-transport--connection-string
                                 field 'name))))
                        fields)))))

(defun hermes-transport--connection-target (raw)
  "Return the displayable, non-secret fields of connection target RAW.
Return nil when RAW lacks the name, kind, or state every frame carries."
  (let ((name (hermes-transport--connection-string raw 'name))
        (kind (hermes-transport--connection-string raw 'kind))
        (state (hermes-transport--connection-string raw 'state)))
    (when (and name kind state)
      (list :name name :kind kind :state state
            :action (hermes-transport--connection-string raw 'action)
            :alias (hermes-transport--connection-string raw 'alias)
            :detail (hermes-transport--connection-string raw 'detail)
            :instructions (hermes-transport--connection-string raw 'instructions)
            :discovery-error
            (hermes-transport--connection-string raw 'discovery_error)
            :connect-url (hermes-transport--connection-url raw)
            :needs (hermes-transport--connection-needs raw)))))

(defun hermes-transport--connection-snapshot (payload)
  "Return the full connection operation snapshot in PAYLOAD, or nil.
PAYLOAD is a `connection.request' or `connection.update' payload, a
`pending_connection' resume snapshot, or an operation RPC result.  Every
frame carries all targets, so the result replaces, never merges, a card.
A directory operation has no targets; only its request carries the
`display' suggestions, so its settlement update has neither."
  (let* ((id (hermes-transport--connection-string payload 'op_id))
         (seq (hermes-transport--get payload 'seq))
         (raw (hermes-transport--connection-list payload 'targets))
         (targets (and (listp raw)
                       (mapcar #'hermes-transport--connection-target raw)))
         (display (hermes-transport--get payload 'display))
         (suggested (and display (hermes-transport--connection-list
                                  display 'suggested)))
         (names (mapcar (lambda (target) (plist-get target :name)) targets)))
    (when (and id (natnump seq)
               (hermes-transport--field-present-p payload 'targets)
               (listp raw) (listp suggested)
               (not (memq nil targets))
               (equal names (seq-uniq names)))
      (list :id id :seq seq :targets targets
            :tool-call-id (hermes-transport--connection-string
                           payload 'tool_call_id)
            :suggested (and (null targets) (seq-filter #'stringp suggested))
            :settled (eq (hermes-transport--get payload 'settled) t)
            :settled-by (hermes-transport--connection-string
                         payload 'settled_by)))))

(defun hermes-dashboard-transport--connection-event (type params payload)
  "Return the structured connection event TYPE from PARAMS and PAYLOAD.
Accept an update only when its owner is the session the frame is routed to;
account operations belong to the Connectors page, not a chat."
  (let ((owner (hermes-transport--get payload 'owner))
        (session (hermes-transport--connection-string params 'session_id)))
    (when (and session
               (or (equal type "connection.request")
                   (and (equal (hermes-transport--get owner 'type) "session")
                        (equal (hermes-transport--get owner 'session_id)
                               session))))
      (when-let* ((snapshot (hermes-transport--connection-snapshot payload)))
        (list :type 'connection :event type :session-id session
              :operation snapshot)))))

(defun hermes-dashboard-transport--frame-execution-generation (params payload)
  "Return the execution generation carried by PARAMS or PAYLOAD, or nil."
  (let ((generation (hermes-transport--get params 'execution_generation)))
    (if (integerp generation)
        generation
      (let ((payload-generation
             (hermes-transport--get payload 'execution_generation)))
        (and (integerp payload-generation) payload-generation)))))

(defun hermes-dashboard-transport--normalize-event-frame (frame)
  "Return normalized transport events for JSON-RPC event FRAME."
  (let* ((params (hermes-transport--get frame 'params))
         (type (hermes-transport--scalar-string
                (hermes-transport--get params 'type)))
         (payload (or (hermes-transport--get params 'payload) '()))
         (events
          (pcase type
            ((or "connection.request" "connection.update")
             (when-let* ((event (hermes-dashboard-transport--connection-event
                                type params payload)))
               (list event)))
            ("gateway.ready"
             (list (hermes-dashboard-transport--status-event
                    type params payload "ready" "Hermes dashboard connected")))
            ("session.info"
             (list (hermes-dashboard-transport--session-info-event
                    type params payload)))
            ("goal.changed"
             (list (plist-put
                    (plist-put (hermes-dashboard-transport--event-base
                                type params payload)
                               :type 'goal)
                    :goal (hermes-dashboard-transport--goal-plist payload))))
            ("error"
             (list (hermes-dashboard-transport--payload-event
                    type params payload 'error)))
            ("status.update"
             (let ((status (hermes-transport--scalar-string
                            (or (hermes-transport--get payload 'kind)
                                (hermes-transport--get payload 'status)))))
               (list (hermes-dashboard-transport--status-event
                      type params payload status
                      (hermes-dashboard-transport--payload-text payload)))))
            ((or "approval.request" "clarify.request" "sudo.request"
                 "secret.request" "terminal.read.request")
             (list (hermes-dashboard-transport--prompt-request-event
                    type params payload)))
            ((or "sudo.expire" "secret.expire" "clarify.expire"
                 "terminal.read.expire")
             (list (hermes-dashboard-transport--prompt-expire-event
                    type params payload)))
            (_ (hermes-dashboard-transport--normalize-activity-events
                type params payload)))))
    (when-let* ((generation
                 (hermes-dashboard-transport--frame-execution-generation
                  params payload)))
      (dolist (event events)
        (plist-put event :execution-generation generation)))
    events))

(defun hermes-dashboard-transport--notification-event (type params payload)
  "Return a normalized notification event for TYPE/PARAMS/PAYLOAD.
`notification.show' carries `level'/`kind'/`ttl_ms'/`key'/`id' alongside its
text; `notification.clear' carries only the `key' that retracts an earlier
keyed notice.  All are surfaced so the chat layer can level, key, and clear
notices instead of flattening them to plain status text."
  (let* ((text (hermes-dashboard-transport--payload-text payload))
         (level (hermes-transport--scalar-string
                 (hermes-transport--get payload 'level)))
         (event (hermes-dashboard-transport--status-event
                 type params payload "notification"
                 (if (and text level (not (member level '("info" ""))))
                     (format "[%s] %s" level text)
                   text))))
    (dolist (field '((level . :level) (kind . :kind) (ttl_ms . :ttl-ms)
                     (key . :notification-key) (id . :notification-id))
                   event)
      (when-let* ((value (hermes-transport--get payload (car field))))
        (setq event (plist-put event (cdr field) value))))))

;;; Observed work projections

(defun hermes-transport-work-string (object field)
  "Return a nonempty string from OBJECT's FIELD, or nil."
  (let ((value (hermes-transport--get object field)))
    (and (stringp value) (not (string-empty-p value)) value)))

;; Roster rows are plain plists keyed by (KIND . ID); a repeated ID keeps
;; its first row.  A malformed row fails the whole read: dropping it would
;; make its worker look finished.

(defun hermes-transport--work-number (object field)
  "Return a nonnegative number from OBJECT's FIELD, or nil."
  (let ((value (hermes-transport--get object field)))
    (and (numberp value) (>= value 0) value)))

(defun hermes-transport--work-rows (result field id-field project)
  "Return PROJECT applied to each of RESULT's FIELD rows.
Signal unless FIELD is an array whose every row is an object carrying a
nonempty ID-FIELD string."
  (let ((rows (and (hash-table-p result) (gethash field result))))
    (unless (and (vectorp rows)
                 (seq-every-p (lambda (row)
                                (and (hash-table-p row)
                                     (hermes-transport-work-string row id-field)))
                              rows))
      (error "Invalid %s roster" field))
    (seq-uniq (mapcar project rows)
              (lambda (a b) (equal (plist-get a :key) (plist-get b :key))))))

(defun hermes-transport-work-delegate-row (row)
  "Return display metadata for `subagent.list' ROW.
A listed worker is running unless the backend says it is queued."
  (let ((id (hermes-transport-work-string row 'subagent_id))
        (status (hermes-transport-work-string row 'status)))
    (list :key (cons 'delegate id) :id id :kind 'delegate
          :status status :state (if (equal status "queued") 'queued 'running)
          :parent (hermes-transport-work-string row 'parent_id)
          :depth (hermes-transport--work-number row 'depth)
          :delegation-id (hermes-transport-work-string row 'delegation_id)
          :goal (or (hermes-transport-work-string row 'goal) "—")
          :model (or (hermes-transport-work-string row 'model) "—")
          :started (hermes-transport--work-number row 'started_at)
          :tool-count (hermes-transport--work-number row 'tool_count)
          :last-tool (hermes-transport-work-string row 'last_tool)
          :accepting-steer (eq (hermes-transport--get row 'accepting_steer) t))))

(defun hermes-transport-work-failure-row (row)
  "Return read-only worker metadata for persisted failed task ROW."
  (let* ((delegation (hermes-transport-work-string row 'delegation_id))
         (index (hermes-transport--get row 'task_index)))
    (unless (and (integerp index) (>= index 0))
      (error "Invalid delegation task index"))
    (list :key (cons 'delegate (format "delegation:%s:%d" delegation index))
          :id (format "delegation:%s:%d" delegation index) :kind 'delegate
          :persisted t :state 'failed
          :delegation-id delegation :task-index index
          :status (hermes-transport-work-string row 'status)
          :goal (or (hermes-transport-work-string row 'goal) "—")
          :error (hermes-transport-work-string row 'error)
          :started (hermes-transport--work-number row 'dispatched_at)
          :finished (hermes-transport--work-number row 'completed_at))))

(defun hermes-transport-work-subagents (result)
  "Return worker rows from lossless `subagent.list' RESULT.
Signal for a missing live roster or a malformed roster array.
An absent delegation array is accepted for older backends."
  (append (hermes-transport--work-rows result "subagents" 'subagent_id
                                      #'hermes-transport-work-delegate-row)
          (when (and (hash-table-p result) (gethash "delegations" result))
            (hermes-transport--work-rows result "delegations" 'delegation_id
                                         #'hermes-transport-work-failure-row))))

(defun hermes-transport-work-process-state (status exit-code reason)
  "Return the process state for wire STATUS, EXIT-CODE and completion REASON.
Anything not reported as exited is running, as in the Hermes TUI."
  (cond ((not (equal status "exited")) 'running)
        ((equal reason "failed_start") 'failed)
        ((member reason '("killed" "lost")) (intern reason))
        ((and (integerp exit-code) (/= exit-code 0)) 'failed)
        (t 'done)))

(defun hermes-transport-work-last-line (text)
  "Return the last nonblank line of TEXT, or nil.
Skip a final bare `logout', which a login shell prints as it exits."
  (and (stringp text)
       (let ((lines (split-string text "\n" t "[ \t\r]+")))
         (car (last (if (equal (car (last lines)) "logout") (butlast lines) lines))))))

(defun hermes-transport-work-process-row (row)
  "Return display metadata for `process.list' ROW.
Elapsed time comes from `uptime_seconds'; the wire `started_at' is a
zone-less local timestamp and is ignored."
  (let ((id (hermes-transport-work-string row 'session_id))
        (status (hermes-transport-work-string row 'status))
        (exit (hermes-transport--get row 'exit_code))
        (reason (hermes-transport-work-string row 'completion_reason)))
    (list :key (cons 'process id) :id id :kind 'process :status status
          :state (hermes-transport-work-process-state status exit reason)
          :exit-code (and (integerp exit) exit) :reason reason
          :command (or (hermes-transport-work-string row 'command) "—")
          :cwd (or (hermes-transport-work-string row 'cwd) "—")
          :output-tail (or (hermes-transport-work-string row 'output_tail) "—")
          :last-line (hermes-transport-work-last-line
                      (hermes-transport--get row 'output_preview))
          :uptime (hermes-transport--work-number row 'uptime_seconds)
          :exited-at (hermes-transport--work-number row 'exited_at))))

(defun hermes-transport-work-processes (result)
  "Return process rows from lossless `process.list' RESULT.
Signal for a missing or malformed process array."
  (hermes-transport--work-rows result "processes" 'session_id
                               #'hermes-transport-work-process-row))

(provide 'hermes-transport)
;;; hermes-transport.el ends here
