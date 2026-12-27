;;; hermes-sessions.el --- Session browser for Hermes  -*- lexical-binding: t; -*-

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

;; A `tabulated-list' browser over the dashboard `session.list' method.  RET
;; resumes the selected session in a fresh chat buffer; auxiliary commands view
;; history and manage stored sessions through dashboard RPCs.

;;; Code:

(require 'hermes-buffer)
(require 'cl-lib)
(require 'subr-x)
(require 'tabulated-list)
(require 'url-util)
(require 'hermes-transport)
(require 'hermes-dashboard-transport)
(require 'hermes-dashboard-rpc)
(require 'hermes-promise)
(require 'hermes-browser)
(require 'hermes-chat)
(require 'hermes-session-title)

(autoload 'hermes-list-foreign-sessions "hermes-foreign" nil t)

(defvar-local hermes-sessions--catalogue-profile nil
  "Explicit backend profile for stored catalogue paging, or nil for RPC.")
(defvar hermes-sessions--append-catalogue nil
  "Non-nil only while dispatching an explicit next catalogue window.")

(defvar-local hermes-sessions--catalogue-offset 0
  "Requested stored catalogue window offset, independent of pinned extras.")
(defvar-local hermes-sessions--catalogue-next-offset 0
  "Next requested window, advanced only after successful readback.")
(defvar-local hermes-sessions--catalogue-total nil
  "Last backend count for stored catalogue paging.")

(defvar-local hermes-sessions--session-map nil
  "Hash table mapping session ids to session alists in a browser buffer.")

(defvar-local hermes-sessions--detail-session nil
  "Session alist rendered in the current detail buffer.")

(defvar-local hermes-sessions--detail-messages nil
  "History messages rendered in the current detail buffer.")

(defvar-local hermes-sessions--detail-count nil
  "Total history message count reported for the current detail buffer.")

(defvar-local hermes-sessions--all-profiles nil
  "Non-nil when the browser lists sessions from every profile.")

(defvar-local hermes-sessions--archived-filter "exclude"
  "Archived-session filter used by the REST list endpoint.")

(defvar-local hermes-sessions--search-query nil
  "Current session search query, or nil for normal listing.")

(defvar-local hermes-sessions--search-profile nil
  "Profile scope for session search, or nil for the dashboard default.")

(defun hermes-sessions--non-empty-field (session key)
  "Return SESSION's KEY as a non-empty display string, or nil."
  (hermes-transport--non-empty-string
   (hermes-transport--display-field session key)))

(defun hermes-sessions--id (session)
  "Return SESSION's durable id."
  (hermes-transport--display-field session 'id))

(defun hermes-sessions--profile (session)
  "Return SESSION's owning profile, or nil for the dashboard default."
  (hermes-sessions--non-empty-field session 'profile))

(defun hermes-sessions--identity (session)
  "Return SESSION's profile-qualified row identity."
  (cons (or (hermes-sessions--profile session) "")
        (hermes-sessions--id session)))

(defun hermes-sessions--live-id (session)
  "Return SESSION's live dashboard id, or nil."
  (let ((id (hermes-transport--display-field session 'live_session_id)))
    (and (not (string-empty-p id)) id)))

(defun hermes-sessions--message-count (session)
  "Return SESSION's message count as a display string."
  (format "%s" (or (hermes-transport--get session 'message_count) 0)))

(defun hermes-sessions--sessions-by-id (sessions)
  "Return a hash table mapping SESSIONS by profile-qualified identity."
  (let ((table (make-hash-table :test #'equal)))
    (dolist (session sessions table)
      (let ((id (hermes-sessions--id session)))
        (unless (string-empty-p id)
          (puthash (hermes-sessions--identity session) session table))))))

(defun hermes-sessions--rows (sessions)
  "Return `tabulated-list' entries for SESSIONS, a list of session alists."
  (mapcar
   (lambda (session)
     (let ((id (hermes-sessions--id session)))
       (list (hermes-sessions--identity session)
             (vector (hermes-browser--face-cell id 'hermes-browser-identifier)
                     (hermes-browser--face-cell
                      (hermes-session-title-browser-display
                       (hermes-transport--display-field session 'title))
                      'hermes-browser-title)
                     (hermes-browser--face-cell
                      (hermes-sessions--message-count session)
                      'hermes-browser-message-count)
                     (hermes-browser--face-cell
                      (hermes-transport--display-field session 'source)
                      'hermes-browser-source)
                     (hermes-browser--face-cell
                      (hermes-transport--display-field session 'profile)
                      'hermes-browser-profile)
                     (hermes-browser--status-cell
                      (symbol-name (hermes-sessions--pin-state session)))))))
   sessions))

(defun hermes-sessions--result-sessions (result)
  "Return session records from list or search RESULT."
  (or (hermes-transport--get result 'sessions)
      (mapcar
       (lambda (hit)
         (if (hermes-transport--get hit 'id)
             hit
           (append `((id . ,(hermes-transport--get hit 'session_id))
                     (title . ,(hermes-transport--get hit 'snippet))
                     ,@(and hermes-sessions--search-profile
                            `((profile . ,hermes-sessions--search-profile))))
                   hit)))
       (or (hermes-transport--get result 'results) '()))))

(defun hermes-sessions--merge-live-and-stored (live stored)
  "Return a result combining LIVE and STORED `session.list' results.
LIVE rows come first and keep their live fields; each STORED row whose
durable id is not already present follows in gateway order."
  (let ((seen (make-hash-table :test #'equal))
        (sessions nil))
    (dolist (result (list live stored))
      (dolist (session (hermes-transport--get result 'sessions))
        (let ((id (hermes-sessions--id session)))
          (unless (or (string-empty-p id) (gethash id seen))
            (puthash id t seen)
            (push session sessions)))))
    (list (cons 'sessions (nreverse sessions)) (cons 'scope "live+stored"))))

(defun hermes-sessions--result-rows (result)
  "Return `tabulated-list' entries for a session list or search RESULT."
  (hermes-sessions--rows (hermes-sessions--result-sessions result)))

(defun hermes-sessions--record-result (result)
  "Cache RESULT's sessions by durable id for the row commands."
  (setq hermes-sessions--catalogue-total (hermes-transport--get result 'total))
  (when-let* ((offset (hermes-transport--get result 'offset)))
    (setq hermes-sessions--catalogue-offset offset
          hermes-sessions--catalogue-next-offset (+ offset 100)))
  (setq hermes-sessions--session-map
        (hermes-sessions--sessions-by-id
         (hermes-sessions--result-sessions result))))

(defun hermes-sessions--rest (client method path &optional body query)
  "Return a dashboard REST METHOD PATH promise through CLIENT.
BODY and QUERY extend the request.  Fence session edits with a fresh snapshot."
  (if (not (member method '("PATCH" "DELETE")))
      (hermes-dashboard-transport-api-request-async
       method path :body body :query query :client client)
    (let* ((guard hermes-dashboard-transport--api-dispatch-guard)
           (profile (or (alist-get 'profile body) (alist-get 'profile query)))
           (send (lambda (identity)
                   (let ((hermes-dashboard-transport--api-dispatch-guard guard))
                     (hermes-dashboard-transport-api-request-async
                      method path :client client
                      :body (if (equal method "PATCH")
                                (append body identity) body)
                      :query (if (equal method "DELETE")
                                 (append query identity) query))))))
      (hermes--promise-then
       (hermes-dashboard-transport-api-request-async
        "GET" (concat path "/mutation-snapshot") :client client
        :query (and profile `((profile . ,profile))) :current-p guard)
       (lambda (snapshot)
         (funcall send (hermes-sessions--mutation-identity snapshot path)))
       (lambda (reason)
         (if (and (stringp reason)
                  (or (string-match-p "(HTTP 404): Not Found\\'" reason)
                      (string-suffix-p
                       (concat "(HTTP 404): No such API endpoint: "
                               path "/mutation-snapshot") reason)))
             (funcall send nil)
           (hermes--promise-rejected reason)))))))

(defun hermes-sessions--mutation-identity (snapshot path)
  "Validate SNAPSHOT for PATH and return a new mutation identity."
  (let ((revision (hermes-transport--get snapshot 'runtime_revision))
        (generation (hermes-transport--get snapshot 'runtime_generation)))
    (unless (and (equal (hermes-transport--get snapshot 'exists) t)
                 (equal path (concat "/api/sessions/"
                                     (url-hexify-string
                                      (or (hermes-transport--get snapshot 'session_id)
                                          ""))))
                 (integerp revision) (>= revision 0)
                 (integerp generation) (>= generation 0))
      (error "Session mutation snapshot unavailable; refresh before trying again"))
    `((request_id . ,(md5 (format "%s:%s:%s:%s" (emacs-pid) (current-time)
                                   (random) path)))
      (expected_revision . ,revision) (expected_generation . ,generation))))



(defun hermes-sessions-list-stored ()
  "Browse a backend profile's stored sessions, including authoritative pins."
  (interactive nil hermes-sessions-mode)
  (let* ((buffer (current-buffer))
         (current (hermes-browser--dispatch-guard nil))
         (profile (read-string "Stored sessions backend profile: " "default")))
    (when (and (funcall current) (not (string-empty-p profile)))
      (with-current-buffer buffer
        (setq hermes-sessions--catalogue-profile profile
              hermes-sessions--catalogue-offset 0
              hermes-sessions--search-query nil
              hermes-sessions--all-profiles nil)
        (hermes-sessions--revert)))))

(defun hermes-sessions-next-page ()
  "Append the next stored-session window, deduplicating pinned backfill."
  (interactive nil hermes-sessions-mode)
  (unless hermes-sessions--catalogue-profile
    (user-error "Open Stored catalogue first"))
  (when (or (not (numberp hermes-sessions--catalogue-total))
            (< hermes-sessions--catalogue-next-offset hermes-sessions--catalogue-total))
    (let ((hermes-sessions--append-catalogue t))
      (hermes-sessions--revert))))

(defun hermes-sessions--catalogue (client)
  "Read one requested stored catalogue window from CLIENT."
  (let ((offset (if hermes-sessions--append-catalogue
                    hermes-sessions--catalogue-next-offset 0))
        (previous (and hermes-sessions--append-catalogue
                       (hash-table-values hermes-sessions--session-map))))
    (hermes--promise-then
     (hermes-sessions--rest
      client "GET" "/api/sessions" nil
      `((profile . ,hermes-sessions--catalogue-profile)
        (limit . 100) (offset . ,offset)
        (archived . ,hermes-sessions--archived-filter)))
     (lambda (result)
       ;; New authoritative rows replace older copies; limit counts windows,
       ;; not the potentially larger response containing pinned extras.
       `((sessions . ,(hash-table-values
                       (hermes-sessions--sessions-by-id
                        (append previous (hermes-transport--get result 'sessions)))))
         (offset . ,offset)
         (total . ,(hermes-transport--get result 'total)))))))

(defun hermes-sessions--fetch (client)
  "Return current session browser result through CLIENT.
The default listing combines the gateway live feed with its stored
sessions; a refused stored listing degrades to the live feed alone."
  (cond
   (hermes-sessions--catalogue-profile (hermes-sessions--catalogue client))
   (hermes-sessions--search-query
    (hermes-sessions--rest
     client "GET" "/api/sessions/search" nil
     (append `((q . ,hermes-sessions--search-query) (limit . 100))
             (and hermes-sessions--search-profile
                  `((profile . ,hermes-sessions--search-profile))))))
   ((or hermes-sessions--all-profiles
        (not (equal hermes-sessions--archived-filter "exclude")))
    (hermes-sessions--rest
     client "GET" "/api/profiles/sessions" nil
     `((profile . "all") (limit . 100)
       (archived . ,hermes-sessions--archived-filter))))
   (t
    (hermes--promise-then
     (hermes--promise-all
      (list
       (hermes-dashboard-transport-call-fn
        #'hermes-dashboard-transport-session-list client)
       (hermes--promise-catch
        (hermes-dashboard-transport-call-fn
         #'hermes-dashboard-transport-session-list client
         :scope "stored")
        (lambda (_reason) nil))))
     (lambda (results)
       (hermes-sessions--merge-live-and-stored
        (car results) (cadr results)))))))

(defun hermes-sessions--scope-description ()
  "Return the active query scope from this session browser."
  (cond
   (hermes-sessions--catalogue-profile
    (format "Stored sessions · %s · Through window %d · g refresh, > next"
            hermes-sessions--catalogue-profile hermes-sessions--catalogue-offset))
   (hermes-sessions--search-query
      (format "Hermes Sessions · Search: %s · Profile: %s"
              (truncate-string-to-width hermes-sessions--search-query 24 nil nil t)
              (or hermes-sessions--search-profile "dashboard default")))
   (t (format "Hermes Sessions · Archived: %s · Profiles: %s"
            hermes-sessions--archived-filter
            (if (or hermes-sessions--all-profiles
                    (not (equal hermes-sessions--archived-filter "exclude")))
                "all" "dashboard default")))))

;;;###autoload (autoload 'hermes-list-sessions "hermes-sessions" nil t)
(hermes-define-list-browser sessions
  :title "Hermes Sessions"
  :buffer "*Hermes Sessions*"
  :command hermes-list-sessions
  :doc "Major mode listing resumable Hermes dashboard sessions."
  :command-doc "List resumable Hermes dashboard sessions in a browser buffer.
Reuses a live chat connection when one exists; otherwise connects a transient
client just for the listing."
  :columns [("Session" 22 t) ("Title" 36 t) ("Msgs" 6 t) ("Source" 12 t)
            ("Profile" 14 t) ("Pin" 9 t)]
  :description #'hermes-sessions--scope-description
  :help (:group "Open"
         hermes-sessions-open "Resume chat"
         hermes-sessions-view "View history"
         hermes-sessions-export "Export"
         :group "Session"
         hermes-sessions-rename "Rename"
         hermes-sessions-delete "Delete"
         hermes-sessions-archive "Archive"
         hermes-sessions-unarchive "Unarchive"
         :group "Stored"
         hermes-sessions-list-stored "Stored catalogue"
         hermes-sessions-next-page "Next window"
         hermes-list-foreign-sessions "Foreign histories"
         :group "Keep"
         hermes-sessions-toggle-pin #'hermes-sessions--pin-label
         :row
         :group "Scope"
         hermes-sessions-toggle-archived "Toggle archived"
         hermes-sessions-search "Search"
         hermes-sessions-list-all-profiles "All profiles")
  :fetch #'hermes-sessions--fetch
  :rows #'hermes-sessions--result-rows
  :on-result #'hermes-sessions--record-result
  :on-mode (lambda ()
             (setq-local hermes-browser--snapshot-variables
                         '(hermes-sessions--session-map)))
  :keys ("RET" #'hermes-sessions-open
         "v" #'hermes-sessions-view
         "k" #'hermes-sessions-toggle-pin
         "l" #'hermes-sessions-list-stored
         "F" #'hermes-list-foreign-sessions
         ">" #'hermes-sessions-next-page
         "f" #'hermes-sessions-view
         "b" #'quit-window
         "r" #'hermes-sessions-rename
         "d" #'hermes-sessions-delete
         "a" #'hermes-sessions-archive
         "u" #'hermes-sessions-unarchive
         "A" #'hermes-sessions-toggle-archived
         "s" #'hermes-sessions-search
         "P" #'hermes-sessions-list-all-profiles
         "w" #'hermes-sessions-export))

(defvar-keymap hermes-session-detail-mode-map
  :doc "Keymap for `hermes-session-detail-mode'."
  :parent special-mode-map
  "RET" #'hermes-sessions-open
  "g" #'hermes-sessions-view
  "k" #'hermes-sessions-toggle-pin
  "n" #'forward-line
  "p" #'previous-line
  "f" #'forward-char
  "b" #'backward-char
  "r" #'hermes-sessions-rename
  "d" #'hermes-sessions-delete
  "a" #'hermes-sessions-archive
  "u" #'hermes-sessions-unarchive
  "w" #'hermes-sessions-export
  "h" #'describe-mode)

(keymap-popup-annotate hermes-session-detail-mode-map
  :popup-key "?" :exit-key "C-g" :description "Hermes Session"
  :group "Open"
  hermes-sessions-open "Resume chat"
  hermes-sessions-export "Export"
  :group "Session"
  hermes-sessions-rename "Rename"
  hermes-sessions-delete "Delete"
  hermes-sessions-archive "Archive"
  hermes-sessions-unarchive "Unarchive"
  :group "Keep"
  hermes-sessions-toggle-pin #'hermes-sessions--pin-label
  :group "View"
  hermes-sessions-view "Refresh"
  describe-mode "Describe mode"
  quit-window "Quit view")

(put 'hermes-session-detail-mode-map-popup 'command-modes '(hermes-session-detail-mode))

(define-derived-mode hermes-session-detail-mode special-mode "Hermes Session"
  "Major mode showing one Hermes session's history."
  :interactive nil)

(defun hermes-sessions--session-from-entry (identity entry)
  "Return a session alist from row IDENTITY and tabulated ENTRY."
  `((id . ,(cdr identity))
    (title . ,(or (and entry (> (length entry) 1) (aref entry 1)) ""))
    (message_count . ,(or (and entry (> (length entry) 2) (aref entry 2)) 0))
    (source . ,(or (and entry (> (length entry) 3) (aref entry 3)) ""))
    (profile . ,(or (car identity)
                    (and entry (> (length entry) 4) (aref entry 4)) ""))))

(defun hermes-sessions--selected-session ()
  "Return the current browser or detail session, or signal `user-error'."
  (cond
   ((derived-mode-p 'hermes-sessions-mode)
    (let ((identity (tabulated-list-get-id))
          (entry (tabulated-list-get-entry)))
      (unless identity
        (user-error "No Hermes session on this line"))
      (or (and hermes-sessions--session-map
               (gethash identity hermes-sessions--session-map))
          (hermes-sessions--session-from-entry identity entry))))
   ((derived-mode-p 'hermes-session-detail-mode)
    (or hermes-sessions--detail-session
        (user-error "No Hermes session in this buffer")))
   (t
    (user-error "Not in a Hermes sessions buffer"))))

(defun hermes-sessions-search (query &optional profile)
  "Search dashboard sessions for QUERY scoped to optional PROFILE."
  (interactive (list (read-string "Search sessions: "
                                  hermes-sessions--search-query)
                     (read-string "Profile (blank for dashboard default): "
                                  hermes-sessions--search-profile)) hermes-sessions-mode)
  (setq hermes-sessions--catalogue-profile nil
        hermes-sessions--search-query
        (hermes-transport--non-blank-string query)
        hermes-sessions--search-profile
        (hermes-transport--non-blank-string profile))
  (hermes-sessions--revert))

(defun hermes-sessions-list-all-profiles ()
  "List sessions aggregated across every Hermes profile."
  (interactive nil hermes-sessions-mode)
  (setq hermes-sessions--catalogue-profile nil
        hermes-sessions--all-profiles t
        hermes-sessions--search-query nil)
  (hermes-sessions--revert))

(defun hermes-sessions-toggle-archived ()
  "Toggle the browser between active and archived sessions."
  (interactive nil hermes-sessions-mode)
  (setq hermes-sessions--catalogue-offset 0
        hermes-sessions--archived-filter
        (if (equal hermes-sessions--archived-filter "only") "exclude" "only")
        hermes-sessions--search-query nil)
  (hermes-sessions--revert))


;;; Server-owned pin state

(defun hermes-sessions--pin-state (session)
  "Return SESSION's known pin state, or `unknown' when not exposed."
  (let ((value (hermes-transport--get session 'pinned)))
    (cond ((memq value '(t 1)) 'pinned)
          ((memq value '(:false 0)) 'unpinned)
          ;; REST normalization can preserve an explicit nil JSON false.
          ((and (null value)
                (cl-some (lambda (key)
                           (not (eq (hermes-transport--member-value session key)
                                    hermes-transport--missing)))
                         (hermes-transport--key-candidates 'pinned))) 'unpinned)
          (t 'unknown))))

(defun hermes-sessions--pin-label ()
  "Return a pin action label with the selected session's current value."
  (format "Pin: %s" (condition-case nil
                        (hermes-sessions--pin-state
                         (hermes-sessions--selected-session))
                      (user-error 'unknown))))


(defun hermes-sessions--with-field (session key value)
  "Return a copy of SESSION with KEY shadowed by VALUE."
  (cond ((hash-table-p session)
         (let ((copy (copy-hash-table session))) (puthash key value copy) copy))
        ((hermes-transport--plist-p session)
         (append (list (intern (concat ":" (symbol-name key))) value) session))
        (t (cons (cons key value) session))))

(defun hermes-sessions--pin-project (session state &optional profile)
  "Render authoritative pin STATE for SESSION in this owner only.
Retain readback PROFILE for later pins without changing the row identity."
  (let* ((identity (hermes-sessions--identity session))
         (updated (hermes-sessions--with-field session 'pinned state))
         (updated (if profile (hermes-sessions--with-field updated 'pin_profile profile)
                    updated)))
    (if (derived-mode-p 'hermes-session-detail-mode)
        (hermes-sessions--render-detail-contents
         updated hermes-sessions--detail-messages hermes-sessions--detail-count)
      (when (hash-table-p hermes-sessions--session-map)
        (puthash identity updated hermes-sessions--session-map))
      (when-let* ((entry (assoc identity tabulated-list-entries)))
        (aset (cadr entry) 5
              (hermes-browser--status-cell
               (symbol-name (hermes-sessions--pin-state updated))))
        (hermes-browser--preserve-reading-position
         (lambda () (tabulated-list-print t)))))))

(defun hermes-sessions--pin-readback (client guard path profile write value)
  "Read pin PATH with PROFILE on CLIENT under GUARD after optional WRITE VALUE.
Reconcile uncertain writes once without resending them."
  (let ((readback (lambda (_receipt)
                    (if (funcall guard)
                        (hermes-dashboard-transport-api-request-async
                         "GET" path :query (and profile `((profile . ,profile)))
                         :client client :current-p guard)
                      (hermes--promise-rejected "Retired pin readback")))))
    (if write
        (hermes--promise-then
         (hermes--promise-catch
          (hermes-sessions--rest
           client "PATCH" path
           (append (and profile `((profile . ,profile)))
                   `((pinned . ,value))))
          (lambda (_reason) nil))
         readback)
      (funcall readback nil))))

(defun hermes-sessions--pin-request (write value)
  "Read the selected pin, or WRITE explicit VALUE and reconcile its record.
Never retry a mutation after an uncertain outcome."
  (when hermes-browser--owned-cleanup
    (user-error "Pin request pending; refresh to reconcile before another change"))
  (let* ((session (hermes-sessions--selected-session))
         (identity (copy-tree (hermes-sessions--identity session)))
         (profile (or (hermes-sessions--profile session)
                      (hermes-sessions--non-empty-field session 'pin_profile)))
         (path (concat "/api/sessions/"
                       (url-hexify-string (hermes-sessions--id session))))
         (buffer (current-buffer)))
    (hermes-browser--next-request-generation)
    (let* ((owner (hermes-browser--dispatch-guard nil))
           (current (lambda ()
                      (and (funcall owner)
                           (with-current-buffer buffer
                             (equal identity
                                    (condition-case nil
                                        (hermes-sessions--identity
                                         (hermes-sessions--selected-session))
                                      (user-error nil))))))))
      (hermes-sessions--pin-project session 'unknown)
      (setq hermes-browser--status (if write "Saving" "Loading"))
      (hermes-browser--run-owned
       (lambda (client guard)
         (hermes-sessions--pin-readback client guard path profile write value))
       current
       (lambda (result)
         (unless (and (equal (hermes-sessions--id result) (cdr identity))
                      (or (null profile)
                          (not (hermes-sessions--profile result))
                          (equal profile (hermes-sessions--profile result))))
           (error "Pin readback returned another session"))
         (let ((state (hermes-sessions--pin-state result)))
           (hermes-sessions--pin-project
            session (pcase state ('pinned t) ('unpinned :false) (_ 'unknown))
            (hermes-sessions--profile result))
           (setq hermes-browser--status
                 (if (eq state 'unknown) "Pin unavailable on this backend"
                   (format "Pin: %s (read back)" state)))))
       (lambda (reason)
         (hermes-sessions--pin-project session 'unknown)
         (hermes-browser--read-error reason))))))

(defun hermes-sessions-pin ()
  "Pin the selected stored session on its owning backend profile."
  (interactive nil hermes-sessions-mode hermes-session-detail-mode)
  (hermes-sessions--pin-request t t))

(defun hermes-sessions-unpin ()
  "Unpin the selected stored session on its owning backend profile."
  (interactive nil hermes-sessions-mode hermes-session-detail-mode)
  (hermes-sessions--pin-request t :false))

(defun hermes-sessions-toggle-pin ()
  "Toggle a known pin, or fetch its unknown state without changing it."
  (interactive nil hermes-sessions-mode hermes-session-detail-mode)
  (pcase (hermes-sessions--pin-state (hermes-sessions--selected-session))
    ('pinned (hermes-sessions-unpin))
    ('unpinned (hermes-sessions-pin))
    (_ (hermes-sessions--pin-request nil nil))))

(defun hermes-sessions--set-archived (archived)
  "Set the selected session's ARCHIVED state through dashboard REST."
  (let* ((session (hermes-sessions--selected-session))
         (id (hermes-sessions--id session))
         (profile (hermes-sessions--non-empty-field session 'profile))
         (origin (current-buffer))
         (origin-mode (if (derived-mode-p 'hermes-session-detail-mode)
                          'hermes-session-detail-mode
                        'hermes-sessions-mode)))
    (when (string-empty-p id)
      (user-error "No Hermes session id to update"))
    (let ((generation (hermes-browser--next-request-generation)))
      (hermes-browser--run-on-client
       (lambda (client)
         (hermes-sessions--rest
          client "PATCH" (concat "/api/sessions/" (url-hexify-string id))
          (append `((archived . ,(if archived t :false)))
                  (and profile `((profile . ,profile))))))
       (lambda (_result)
         (when (hermes-browser--request-current-mode-p
                origin generation origin-mode)
           (message "Hermes: %s session %s"
                    (if archived "archived" "unarchived") id)
           (when (eq origin-mode 'hermes-sessions-mode)
             (with-current-buffer origin (hermes-sessions--revert)))))))))

(defun hermes-sessions-archive ()
  "Archive the selected Hermes session."
  (interactive nil hermes-sessions-mode hermes-session-detail-mode)
  (hermes-sessions--set-archived t))

(defun hermes-sessions-unarchive ()
  "Restore the selected archived Hermes session."
  (interactive nil hermes-sessions-mode hermes-session-detail-mode)
  (hermes-sessions--set-archived nil))

(defalias 'hermes-sessions--display-string #'hermes-transport--display-string
  "Return a readable display string for VALUE.")

(defun hermes-sessions--message-role (message)
  "Return MESSAGE's role as a lowercase string."
  (downcase (or (hermes-transport--scalar-string
                 (hermes-transport--get message 'role))
                "system")))

(defun hermes-sessions--message-text (message)
  "Return MESSAGE's readable text body, or nil when the backend hides it."
  (and-let* ((projection (hermes-transport-history-projection message)))
    (hermes-transport-history-text projection)))

(defun hermes-sessions--markdown (session messages)
  "Return SESSION and MESSAGES as Markdown."
  (string-join
   (cons (format "# %s\n\nSession: `%s`"
                 (or (hermes-sessions--non-empty-field session 'title)
                     "Hermes session")
                 (hermes-sessions--id session))
         (delq nil
               (mapcar (lambda (message)
                         (when-let* ((text (hermes-sessions--message-text message)))
                           (format "## %s\n\n%s"
                                   (hermes-sessions--message-label message)
                                   text)))
                       messages)))
   "\n\n"))

(defun hermes-sessions--write-export (session messages file)
  "Write SESSION MESSAGES as Markdown to FILE."
  (with-temp-file file
    (insert (hermes-sessions--markdown session messages) "\n"))
  (message "Hermes: exported session %s" (hermes-sessions--id session)))

(defun hermes-sessions-export (file)
  "Fetch selected session history and export it as Markdown to FILE."
  (interactive
   (let* ((session (hermes-sessions--selected-session))
          (id (hermes-sessions--id session)))
     (list (read-file-name "Export session to: " nil
                           (format "hermes-session-%s.md" id)))) hermes-sessions-mode hermes-session-detail-mode)
  (let* ((session (hermes-sessions--selected-session))
         (history-id (hermes-sessions--history-id session))
         (origin (current-buffer))
         (mode major-mode)
         (generation (hermes-browser--next-request-generation)))
    ;; A detail cache may predate pagination or contain only a partial view.
    (hermes-browser--run-on-client
     (lambda (client)
       (hermes-sessions--history-promise
        client history-id (hermes-sessions--id session)
        (hermes-sessions--profile session)))
     (lambda (result)
       (when (hermes-browser--request-current-mode-p origin generation mode)
         (hermes-sessions--write-export
          session (hermes-transport--get result 'messages) file))))))

(defun hermes-sessions--tool-name (message)
  "Return MESSAGE's tool name, or nil."
  (or (hermes-sessions--non-empty-field message 'name)
      (hermes-sessions--non-empty-field message 'tool_name)))

(defun hermes-sessions--message-label (message)
  "Return a readable label for MESSAGE."
  (let ((role (hermes-sessions--message-role message)))
    (if (string= role "tool")
        (if-let* ((name (hermes-sessions--tool-name message)))
            (format "tool: %s" name)
          "tool")
      role)))

(defun hermes-sessions--message-tool-calls (message)
  "Return a list of tool invocation records from MESSAGE."
  (let ((calls (hermes-transport--get message 'tool_calls)))
    (cond
     ((null calls) nil)
     ((vectorp calls) (append calls nil))
     ((hermes-transport--object-p calls) (list calls))
     ((listp calls) calls))))

(defun hermes-sessions--insert-tool-call (tool-call)
  "Insert TOOL-CALL details at point."
  (let* ((function (hermes-transport--get tool-call 'function))
         (name (or (hermes-sessions--non-empty-field function 'name)
                   (hermes-sessions--non-empty-field tool-call 'name)
                   "tool"))
         (id (hermes-transport--display-field tool-call 'id))
         (args (hermes-sessions--display-string
                (or (hermes-transport--get function 'arguments)
                    (hermes-transport--get tool-call 'arguments)))))
    (insert (propertize (format "  tool-call: %s" name)
                        'face 'font-lock-function-name-face))
    (unless (string-empty-p id)
      (insert (format " <%s>" id)))
    (insert "\n")
    (when (and args (not (string-empty-p args)))
      (insert args "\n"))))

(defun hermes-sessions--insert-message (message)
  "Insert one history MESSAGE at point, unless the backend hides it."
  (when-let* ((text (hermes-sessions--message-text message)))
    (insert (propertize (format "[%s]\n" (hermes-sessions--message-label message))
                        'face 'font-lock-keyword-face))
    (insert (if (string-empty-p text) "[empty]" text) "\n")
    (dolist (tool-call (hermes-sessions--message-tool-calls message))
      (hermes-sessions--insert-tool-call tool-call))
    (insert "\n")))

(defun hermes-sessions--detail-buffer-name (session)
  "Return the detail buffer name for SESSION."
  (let ((id (hermes-sessions--id session))
        (profile (hermes-sessions--profile session)))
    (if (string-empty-p id)
        "*Hermes Session*"
      (format "*Hermes Session: %s%s*"
              (if profile (concat profile "/") "") id))))

(defun hermes-sessions--render-detail-contents (session messages count)
  "Render SESSION's MESSAGES in the current detail buffer.
COUNT, when non-nil, is the total history count reported by the gateway.
Retain logical reading positions when replacing existing contents."
  (unless (derived-mode-p 'hermes-session-detail-mode)
    (hermes-session-detail-mode))
  (hermes-browser--preserve-reading-position
   (lambda ()
     (setq hermes-sessions--detail-session session
           hermes-sessions--detail-messages messages
           hermes-sessions--detail-count count)
     (let ((inhibit-read-only t))
       (erase-buffer)
       (let ((title (hermes-transport--display-field session 'title))
             (id (hermes-sessions--id session))
             (source (hermes-transport--display-field session 'source)))
         (insert (format "Session: %s\n" (if (string-empty-p title) id title)))
         (insert (format "ID: %s\n" id))
         (insert (format "Pin: %s\n" (hermes-sessions--pin-state session)))
         (unless (string-empty-p source)
           (insert (format "Source: %s\n" source)))
         (insert (format "Messages: %s\n\n" (or count (length messages)))))
       (if messages
           (dolist (message messages)
             (hermes-sessions--insert-message message))
         (insert "No messages.\n"))
       (goto-char (point-min))))))

(defun hermes-sessions--render-detail
    (session messages &optional count display instance)
  "Display SESSION's MESSAGES in a native detail buffer.
COUNT, when non-nil, is the total history count reported by the gateway.
DISPLAY pops the buffer when non-nil; a `g' refresh from within it omits that.
INSTANCE is inherited from the session browser when provided."
  (let ((buffer (hermes-buffer--get (hermes-sessions--detail-buffer-name session)
                                    #'hermes-session-detail-mode)))
    (with-current-buffer buffer
      (hermes-sessions--render-detail-contents session messages count)
      (when instance (hermes-browser--own-instance instance)))
    (when display (pop-to-buffer buffer))
    buffer))

(defun hermes-sessions--session-not-found-message-p (message)
  "Return non-nil when MESSAGE is the gateway's missing-session error."
  (and (stringp message)
       (string-match-p "session not found" (downcase message))))

(defun hermes-sessions--method-unsupported-message-p (message)
  "Return non-nil when MESSAGE refuses a method the backend does not serve.
Both Hermes dispatch routes answer JSON-RPC -32601 for such a method, so the
code property decides; the text is never parsed."
  (and (stringp message) (> (length message) 0)
       (eql (get-text-property 0 'hermes-rpc-code message) -32601)))

(defun hermes-sessions--session-with-result (session result)
  "Return SESSION annotated with live ids from RESULT."
  (let ((live-id (hermes-transport--display-field result 'session_id)))
    (if (string-empty-p live-id)
        session
      (append `((live_session_id . ,live-id)) session))))

(defun hermes-sessions--history-id (session)
  "Return the best id for requesting SESSION history."
  (or (hermes-sessions--live-id session)
      (let ((id (hermes-sessions--id session)))
        (and (not (string-empty-p id)) id))))

(defun hermes-sessions--history-promise (client history-id resume-id profile)
  "Return a promise of HISTORY-ID history on CLIENT.
PROFILE selects a stored session database.  If the gateway cannot find an
unqualified live session, read RESUME-ID through the same client's REST scope
without attaching or changing its live session."
  (let ((current-p hermes-dashboard-transport--api-dispatch-guard))
    (if profile
        (hermes-dashboard-transport-session-messages-async
         client resume-id profile current-p)
      (hermes--promise-catch
       (hermes-dashboard-transport-call-fn
        #'hermes-dashboard-transport-session-history client history-id)
       (lambda (message)
         (if (and (hermes-sessions--session-not-found-message-p message)
                  (not (string-empty-p resume-id)))
             (hermes-dashboard-transport-session-messages-async
              client resume-id nil current-p)
           (hermes--promise-rejected message)))))))

(defun hermes-sessions-view ()
  "Show a native detail/history buffer for the selected Hermes session."
  (interactive nil hermes-sessions-mode hermes-session-detail-mode)
  (let* ((session (hermes-sessions--selected-session))
         (history-id (hermes-sessions--history-id session))
         (resume-id (hermes-sessions--id session))
         (profile (hermes-sessions--profile session))
         (detail-p (derived-mode-p 'hermes-session-detail-mode))
         (display (not detail-p))
         (instance (hermes-instance-resolve))
         (origin (current-buffer))
         (generation (hermes-browser--next-request-generation)))
    (unless history-id
      (user-error "No Hermes session id to view"))
    (hermes-browser--run-on-client
     (lambda (client)
       (hermes-sessions--history-promise client history-id resume-id profile))
     (lambda (result)
       (when (hermes-browser--request-current-mode-p
              origin generation
              (if detail-p 'hermes-session-detail-mode 'hermes-sessions-mode))
         (let ((session (hermes-sessions--session-with-result session result))
               (messages (hermes-transport--get result 'messages))
               (count (hermes-transport--get result 'count)))
           (if detail-p
               (with-current-buffer origin
                 (when (derived-mode-p 'hermes-session-detail-mode)
                   (hermes-sessions--render-detail-contents
                    session messages count)))
             (hermes-sessions--render-detail
              session messages count display instance))))))))

(defun hermes-sessions-open ()
  "Resume the selected Hermes session in a chat buffer."
  (interactive nil hermes-sessions-mode hermes-session-detail-mode)
  (let* ((instance (hermes-instance-resolve))
         (session (hermes-sessions--selected-session))
         (id (hermes-sessions--id session))
         (title (hermes-transport--display-field session 'title))
         (profile (hermes-sessions--profile session)))
    (when (string-empty-p id)
      (user-error "No Hermes session id to resume"))
    (hermes-chat-resume-session id title profile instance)))

;;;; Interactive session choice

(defvar hermes-sessions--resume-history nil
  "Minibuffer history for `hermes-sessions--read-resume-choice'.")

(defconst hermes-sessions--timestamp-format "%Y-%m-%d %H:%M:%S"
  "Format of the start timestamp in the resume prompt annotation.")

(defun hermes-sessions--started-at (session)
  "Return SESSION's start time in `hermes-sessions--timestamp-format', or nil.
Numeric start times are formatted as local time; ISO 8601 strings are
parsed first so their offset is applied."
  (let ((value (hermes-transport--get session 'started_at)))
    (cond
     ((numberp value)
      (format-time-string hermes-sessions--timestamp-format
                          (seconds-to-time value)))
     ((and (stringp value) (not (string-empty-p value)))
      (ignore-errors
        (format-time-string hermes-sessions--timestamp-format
                            (date-to-time value)))))))

(defun hermes-sessions--resume-annotation (session)
  "Return the completion annotation for SESSION.
It is the session's start time and nothing else."
  (when-let* ((time (hermes-sessions--started-at session)))
    (concat "  " (propertize time 'face 'completions-annotations))))

(defun hermes-sessions--resume-label (session)
  "Return the completion label naming SESSION.
Canonical Emacs-Hermes titles show their concise label; the timestamp and
creator suffix stay in the stored session record."
  (or (hermes-session-title-chat-display
       (hermes-sessions--non-empty-field session 'title))
      (hermes-sessions--id session)))

(defun hermes-sessions--resume-rows (sessions)
  "Return (LABEL . SESSION) rows for SESSIONS, keeping the listing order.
LABEL is the session title, or its id when untitled.  A title shared by
several sessions gains a bracketed id prefix so every row is selectable."
  (let ((counts (make-hash-table :test #'equal))
        (rows nil))
    (dolist (session sessions)
      (let ((label (hermes-sessions--resume-label session)))
        (puthash label (1+ (gethash label counts 0)) counts)))
    (dolist (session sessions (nreverse rows))
      (let* ((label (hermes-sessions--resume-label session))
             (id (hermes-sessions--id session)))
        (push (cons (if (> (gethash label counts 0) 1)
                        (format "%s [%s]" label
                                (substring id 0 (min 8 (length id))))
                      label)
                    session)
              rows)))))

(defun hermes-sessions--resume-table (rows-cell)
  "Return a completion table over the live rows in ROWS-CELL.
ROWS-CELL is a cons whose car holds (LABEL . SESSION) rows.  It stays
empty until the session listing lands, which is what lets the prompt open
before the request is answered; the backend's order is kept."
  (lambda (string predicate action)
    (if (eq action 'metadata)
        `(metadata
          (category . hermes-session)
          (annotation-function
           . ,(lambda (label)
                (when-let* ((session (cdr (assoc label (car rows-cell)))))
                  (hermes-sessions--resume-annotation session))))
          (display-sort-function . identity)
          (cycle-sort-function . identity))
      (complete-with-action action (mapcar #'car (car rows-cell))
                            string predicate))))

(defun hermes-sessions--resume-sessions (client)
  "Return a promise of the sessions the current listing shows on CLIENT."
  (hermes--promise-map (hermes-sessions--fetch client)
                       #'hermes-sessions--result-sessions))

(defconst hermes-sessions--resume-loading-message
  "Loading sessions list..."
  "Echo-area message shown while the resume prompt waits for its listing.")

(defun hermes-sessions--read-resume-choice ()
  "Read a session to resume in the minibuffer and return it, or nil.
Offer every session in the current listing as its title, annotated with
its start time.  The listing is fetched before
the prompt opens, announced with `hermes-sessions--resume-loading-message'
while it is still arriving, so the prompt never opens on an empty list.
A trimmed input that names no candidate is returned as a session carrying
only its id, so an unlisted session can still be resumed."
  (let ((rows-cell (list nil))
        (request (list :settled nil :failed nil))
        (choice nil))
    (condition-case err
        (hermes-browser--run-on-client
         #'hermes-sessions--resume-sessions
         (lambda (sessions)
           (setf (plist-get request :settled) t)
           (setcar rows-cell (hermes-sessions--resume-rows sessions)))
         (lambda (reason)
           (setf (plist-get request :settled) t
                 (plist-get request :failed) reason)))
      (error (setf (plist-get request :settled) t
                   (plist-get request :failed) (error-message-string err))))
    (unless (plist-get request :settled)
      (message "%s" hermes-sessions--resume-loading-message)
      (let ((deadline (+ (float-time) hermes-dashboard-transport-http-timeout)))
        (while (and (not (plist-get request :settled))
                    (< (float-time) deadline))
          (accept-process-output nil 0.05)))
      (message nil)
      (unless (plist-get request :settled)
        (message "Session list timed out; enter a session id")))
    (when-let* ((failure (plist-get request :failed)))
      (message "Hermes: %s" failure))
    (setq choice (string-trim
                  (or (completing-read "Resume Hermes session: "
                                       (hermes-sessions--resume-table rows-cell)
                                       nil nil nil 'hermes-sessions--resume-history)
                      "")))
    (cond
     ((string-empty-p choice) nil)
     ((cdr (assoc choice (car rows-cell))))
     (t `((id . ,choice))))))

;; The chat facade reads sessions through this registry rather than requiring
;; this file, which is downstream of it.
(setq hermes-chat--read-session-choice-function
      #'hermes-sessions--read-resume-choice)

(defun hermes-sessions--title-empty-p (title)
  "Return non-nil when TITLE is blank."
  (string-empty-p (string-trim (or title ""))))

(defun hermes-sessions--set-title-promise (client session-id title profile)
  "Return a promise setting SESSION-ID's TITLE on CLIENT.
PROFILE targets another profile through REST.  When the backend cannot serve
`session.title' -- an older gateway that cannot find the default profile's
live session, or the Hermes 1.0 gateway, which does not serve the method --
update its durable record through REST without attaching it."
  (let ((guard hermes-dashboard-transport--api-dispatch-guard))
    (if profile
        (hermes-sessions--rest
         client "PATCH" (concat "/api/sessions/" (url-hexify-string session-id))
         `((title . ,title) (profile . ,profile)))
      (hermes--promise-catch
       (hermes-dashboard-transport-call-fn
        #'hermes-dashboard-transport-session-title
        client :session-id session-id :title title)
       (lambda (message)
         (if (or (hermes-sessions--session-not-found-message-p message)
                 (hermes-sessions--method-unsupported-message-p message))
             (let ((hermes-dashboard-transport--api-dispatch-guard guard))
               (hermes-sessions--rest
                client "PATCH"
                (concat "/api/sessions/" (url-hexify-string session-id))
                `((title . ,title))))
           (hermes--promise-rejected message)))))))

(defun hermes-sessions--title-promise (client session-id)
  "Return a promise of SESSION-ID's stored title record on CLIENT.
`session.title' without a title answers it on dashboards that serve that
method; the Hermes 1.0 gateway does not, and `session.info' carries the
stored `title' instead.  Both results expose it as `title'."
  (hermes--promise-catch
   (hermes-dashboard-transport-call-fn
    #'hermes-dashboard-transport-session-title-fetch
    client :session-id session-id)
   (lambda (message)
     (if (hermes-sessions--method-unsupported-message-p message)
         (hermes-dashboard-transport-call-fn
          #'hermes-dashboard-transport-session-info
          client :session-id session-id)
       (hermes--promise-rejected message)))))

(defun hermes-sessions--push-chat-title
    (client session-id title resolve reject)
  "Set SESSION-ID's TITLE on CLIENT; RESOLVE and REJECT receive the outcome.
The chat facade calls this through
`hermes-chat--set-session-title-function'."
  (hermes--promise-then
   (hermes-sessions--set-title-promise client session-id title nil)
   resolve reject))

(defun hermes-sessions--fetch-chat-title (client session-id resolve)
  "Read SESSION-ID's title on CLIENT; RESOLVE receives the record.
A background title read never surfaces its failure, so rejections are dropped.
The chat facade calls this through
`hermes-chat--fetch-session-title-function'."
  (hermes--promise-then
   (hermes-sessions--title-promise client session-id)
   resolve
   #'ignore))

(defun hermes-sessions--store-chat-title (client session-id title)
  "Store SESSION-ID's TITLE on CLIENT through the REST API.
Return a promise of the stored record.  Unlike
`hermes-sessions--push-chat-title', no `session.title' RPC is sent, so the
request finishes after the chat buffer has released its socket.  The chat
facade calls this through `hermes-chat--store-session-title-function'."
  (hermes-sessions--rest
   client "PATCH"
   (concat "/api/sessions/" (url-hexify-string session-id))
   `((title . ,title))))

;; The chat facade pushes and reads titles through this registry rather than
;; requiring the REST fallbacks above, which live in this downstream file.
(setq hermes-chat--set-session-title-function
      #'hermes-sessions--push-chat-title
      hermes-chat--fetch-session-title-function
      #'hermes-sessions--fetch-chat-title
      hermes-chat--store-session-title-function
      #'hermes-sessions--store-chat-title)

(defun hermes-sessions--session-with-title (session title)
  "Return SESSION with TITLE shadowing its previous title field."
  (cons (cons 'title title) session))

(defun hermes-sessions--replace-browser-row-title (identity title)
  "Replace browser row IDENTITY's title with TITLE in the current buffer."
  (when-let* ((entry (assoc identity tabulated-list-entries)))
    (aset (cadr entry) 1
          (hermes-browser--face-cell title 'hermes-browser-title))
    (when hermes-sessions--session-map
      (let ((session (gethash identity hermes-sessions--session-map)))
        (when session
          (puthash identity (hermes-sessions--session-with-title session title)
                   hermes-sessions--session-map))))
    (tabulated-list-print t)))

(defun hermes-sessions--detail-buffer-for-id (identity)
  "Return the owned detail buffer for session IDENTITY, or nil."
  (hermes-buffer--find
   (hermes-sessions--detail-buffer-name
    `((id . ,(cdr identity)) (profile . ,(car identity))))
   'hermes-session-detail-mode))

(defun hermes-sessions--owned-buffer-p (buffer instance mode)
  "Return non-nil when BUFFER is live in MODE and still owns INSTANCE."
  (and (hermes-browser--buffer-mode-p buffer mode)
       (equal instance (buffer-local-value 'hermes-instance buffer))))

(defun hermes-sessions--after-rename (_buffer instance identity title)
  "Update session buffers owned by INSTANCE after renaming IDENTITY to TITLE."
  (when-let* ((browser (hermes-buffer--find "*Hermes Sessions*" 'hermes-sessions-mode)))
    (with-current-buffer browser
      (when (hermes-sessions--owned-buffer-p
             browser instance 'hermes-sessions-mode)
        (hermes-sessions--replace-browser-row-title identity title))))
  (when-let* ((detail (hermes-sessions--detail-buffer-for-id identity)))
    (with-current-buffer detail
      (when (hermes-sessions--owned-buffer-p
             detail instance 'hermes-session-detail-mode)
        (setq hermes-sessions--detail-session
              (hermes-sessions--session-with-title
               hermes-sessions--detail-session title))
        (hermes-sessions--render-detail-contents
         hermes-sessions--detail-session
         hermes-sessions--detail-messages
         hermes-sessions--detail-count)))))

(defun hermes-sessions-rename ()
  "Rename the selected Hermes session after prompting for a title."
  (interactive nil hermes-sessions-mode hermes-session-detail-mode)
  (let* ((session (hermes-sessions--selected-session))
         (id (hermes-sessions--id session))
         (origin (current-buffer))
         (instance (hermes-instance-resolve)))
    (when (string-empty-p id)
      (user-error "No Hermes session id to rename"))
    (let* ((current (hermes-browser--mutation-context
                     (lambda () (hermes-sessions--identity
                                 (hermes-sessions--selected-session)))))
           (title (read-string (format "Rename Hermes session %s to: " id)
                               (hermes-transport--display-field session 'title))))
      (when (funcall current)
        (when (hermes-sessions--title-empty-p title)
          (user-error "Session title required"))
        (with-current-buffer origin
          (hermes-browser--run-owned
           (lambda (client _guard)
             (hermes-sessions--set-title-promise
              client id (string-trim title) (hermes-sessions--profile session)))
           current
           (lambda (_result)
             (message "Hermes: renamed session %s" id)
             (hermes-sessions--after-rename
              origin instance (hermes-sessions--identity session)
              (string-trim title)))
           #'hermes-browser--read-error))))))

(defun hermes-sessions--remove-browser-row (identity)
  "Remove browser row IDENTITY from the current buffer."
  (setq tabulated-list-entries
        (cl-remove identity tabulated-list-entries :key #'car :test #'equal))
  (when hermes-sessions--session-map
    (remhash identity hermes-sessions--session-map))
  (tabulated-list-print t))

(defun hermes-sessions--after-delete (_buffer instance identity)
  "Update session buffers owned by INSTANCE after deleting IDENTITY."
  (when-let* ((browser (hermes-buffer--find "*Hermes Sessions*" 'hermes-sessions-mode)))
    (with-current-buffer browser
      (when (hermes-sessions--owned-buffer-p
             browser instance 'hermes-sessions-mode)
        (hermes-sessions--remove-browser-row identity))))
  (when-let* ((detail (hermes-sessions--detail-buffer-for-id identity)))
    (when (hermes-sessions--owned-buffer-p
           detail instance 'hermes-session-detail-mode)
      (kill-buffer detail))))

(defun hermes-sessions-delete ()
  "Delete the selected Hermes session after an explicit confirmation prompt."
  (interactive nil hermes-sessions-mode hermes-session-detail-mode)
  (let* ((session (hermes-sessions--selected-session))
         (id (hermes-sessions--id session))
         (title (hermes-transport--display-field session 'title))
         (origin (current-buffer))
         (instance (hermes-instance-resolve)))
    (when (string-empty-p id)
      (user-error "No Hermes session id to delete"))
    (let* ((current (hermes-browser--mutation-context
                     (lambda () (hermes-sessions--identity
                                 (hermes-sessions--selected-session)))))
           (confirmed (yes-or-no-p
                       (format "Delete Hermes session %s%s? " id
                               (if (string-empty-p title) ""
                                 (format " (%s)" title))))))
      (when (funcall current)
        (if (not confirmed) (message "Hermes: delete cancelled")
          (with-current-buffer origin
            (hermes-browser--run-owned
             (lambda (client _guard)
               (hermes-sessions--rest
                client "DELETE" (concat "/api/sessions/" (url-hexify-string id))
                nil (and (hermes-sessions--profile session)
                         `((profile . ,(hermes-sessions--profile session))))))
             current
             (lambda (_result)
               (message "Hermes: deleted session %s" id)
               (hermes-sessions--after-delete
                origin instance (hermes-sessions--identity session)))
             #'hermes-browser--read-error)))))))

(provide 'hermes-sessions)
;;; hermes-sessions.el ends here
