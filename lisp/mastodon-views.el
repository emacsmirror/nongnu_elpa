;;; mastodon-views.el --- Minor views functions for mastodon.el  -*- lexical-binding: t -*-

;; Copyright (C) 2020-2024 Marty Hiatt
;; Author: Marty Hiatt <martianh@disroot.org>
;; Maintainer: Marty Hiatt <martianh@disroot.org>
;; Homepage: https://codeberg.org/martianh/mastodon.el

;; This file is not part of GNU Emacs.

;; This file is part of mastodon.el.

;; mastodon.el is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; mastodon.el is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with mastodon.el.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; mastodon-views.el provides minor views functions.

;; These are currently lists, follow suggestions, filters, scheduled toots,
;; follow requests, and instance descriptions.

;; It doesn't include favourites, bookmarks, preferences, trending tags, followed tags, toot edits,

;;; Code:

(require 'cl-lib)
(require 'mastodon-http)
(eval-when-compile
  (require 'mastodon-tl))

(defvar mastodon-mode-map)
(defvar mastodon-tl--horiz-bar)
(defvar mastodon-tl--timeline-posts-count)
(defvar mastodon-profile-credential-account)
(defvar mastodon-profile--account)

(autoload 'mastodon-mode "mastodon")
(autoload 'mastodon-tl--init "mastodon-tl")
(autoload 'mastodon-tl--init-sync "mastodon-tl")
(autoload 'mastodon-tl--field "mastodon-tl")
(autoload 'mastodon-tl--property "mastodon-tl")
(autoload 'mastodon-tl--set-face "mastodon-tl")
(autoload 'mastodon-tl--buffer-type-eq "mastodon-tl")
(autoload 'mastodon-tl--profile-buffer-p "mastodon-tl")
(autoload 'mastodon-tl--goto-first-item "mastodon-tl")
(autoload 'mastodon-tl--do-if-item "mastodon-tl")
(autoload 'mastodon-tl--set-buffer-spec "mastodon-tl")
(autoload 'mastodon-tl--render-text "mastodon-tl")
(autoload 'mastodon-notifications-follow-request-accept "mastodon-notifications")
(autoload 'mastodon-notifications-follow-request-reject "mastodon-notifications")
(autoload 'mastodon-auth--get-account-id "mastodon-auth")
(autoload 'mastodon-toot--iso-to-human "mastodon-toot")
(autoload 'mastodon-toot-schedule-toot "mastodon-toot")
(autoload 'mastodon-toot--compose-buffer "mastodon-toot")
(autoload 'mastodon-toot--set-toot-properties "mastodon-toot")
(autoload 'mastodon-search--propertize-user "mastodon-search")
(autoload 'mastodon-search--insert-users-propertized "mastodon-search")
(autoload 'mastodon-tl--map-alist "mastodon-tl")
(autoload 'mastodon-tl--map-alist-vals-to-alist "mastodon-tl")
(autoload 'mastodon-search--insert-heading "mastodon-search")
(autoload 'mastodon-profile--profile-json "mastodon-profile")
(autoload 'mastodon-profile--pretty-table "mastodon-profile")
(autoload 'mastodon-profile--insert-fields "mastodon-profile")
(autoload 'mastodon-search-propertize-user-handle "mastodon-search")
(autoload 'mastodon-tl--render-base-tag "mastodon-tl")
(autoload 'mastodon-tl--buffer-property "mastodon-tl")
(autoload 'mastodon-profile--item-json "mastodon-profile")


;;; KEYMAPS

;; we copy `mastodon-mode-map', as then all timeline functions are
;; available. this is helpful because if a minor view is the only buffer left
;; open, calling `mastodon' will switch to it, but then we will be unable to
;; switch to timlines without closing the minor view.

;; copying the mode map however means we need to avoid/unbind/override any
;; functions that might interfere with the minor view.

;; this is not redundant, as while the buffer -init function calls
;; `mastodon-mode', it gets overridden in some but not all cases.

(defvar mastodon-views-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map mastodon-mode-map)
    map)
  "Base keymap for minor mastodon views.")

(defvar mastodon-views--view-filters-keymap
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map mastodon-views-map)
    (define-key map (kbd "d") #'mastodon-views-delete-filter)
    (define-key map (kbd "c") #'mastodon-views-create-filter)
    (define-key map (kbd "g") #'mastodon-views-view-filters)
    (define-key map (kbd "u") #'mastodon-views-update-filter)
    (define-key map (kbd "k") #'mastodon-views-delete-filter)
    (define-key map (kbd "a") #'mastodon-views-add-filter-kw)
    (define-key map (kbd "r") #'mastodon-views-remove-filter-kw)
    (define-key map (kbd "U") #'mastodon-views-update-filter-kw)
    map)
  "Keymap for viewing filters.")

(defvar mastodon-views--follow-suggestions-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map mastodon-views-map)
    (define-key map (kbd "g") #'mastodon-views-view-follow-suggestions)
    map)
  "Keymap for viewing follow suggestions.")

(defvar mastodon-views--view-lists-keymap
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map mastodon-views-map)
    (define-key map (kbd "D") #'mastodon-views-delete-list)
    (define-key map (kbd "C") #'mastodon-views-create-list)
    (define-key map (kbd "A") #'mastodon-views-add-account-to-list)
    (define-key map (kbd "R") #'mastodon-views-remove-account-from-list)
    (define-key map (kbd "E") #'mastodon-views-edit-list)
    (define-key map (kbd "g") #'mastodon-views-view-lists)
    map)
  "Keymap for viewing lists.")

(defvar mastodon-views--list-name-keymap
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'mastodon-views-view-timeline-list-at-point)
    (define-key map (kbd "d") #'mastodon-views-delete-list-at-point)
    (define-key map (kbd "a") #'mastodon-views-add-account-to-list-at-point)
    (define-key map (kbd "r") #'mastodon-views-remove-account-from-list-at-point)
    (define-key map (kbd "e") #'mastodon-views-edit-list-at-point)
    (define-key map (kbd "g") #'mastodon-views-view-lists)
    map)
  "Keymap for when point is on list name.")

(defvar mastodon-views--scheduled-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map mastodon-views-map)
    (define-key map (kbd "r") #'mastodon-views-reschedule-toot)
    (define-key map (kbd "c") #'mastodon-views-cancel-scheduled-toot)
    (define-key map (kbd "e") #'mastodon-views-edit-scheduled-as-new)
    (define-key map (kbd "RET") #'mastodon-views-edit-scheduled-as-new)
    (define-key map (kbd "g") #'mastodon-views-view-scheduled-toots)
    map)
  "Keymap for when point is on a scheduled toot.")

(defvar mastodon-views--view-follow-requests-keymap
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map mastodon-views-map)
    ;; make reject binding match the binding in notifs view
    ;; 'r' is then reserved for replying, even tho it is not avail
    ;; in foll-reqs view
    (define-key map (kbd "j") #'mastodon-notifications-follow-request-reject)
    (define-key map (kbd "a") #'mastodon-notifications-follow-request-accept)
    (define-key map (kbd "g") #'mastodon-views-view-follow-requests)
    map)
  "Keymap for viewing follow requests.")


;;; GENERAL FUNCTION

(defun mastodon-views-no-data-str (thing)
  "Return a no-data string for object type THING."
  (propertize
   (format "Looks like you have no %s for now." thing)
   'face 'mastodon-toot-docs-face
   'byline t
   'item-type 'no-item ; for nav
   'item-id "0")) ; so point can move here when no item

(defun mastodon-views--minor-view (view-name insert-fun data)
  "Load a minor view named VIEW-NAME.
BINDINGS-STRING is a string explaining the view's local bindings.
INSERT-FUN is the function to call to insert the view's elements.
DATA is the argument to insert-fun, usually JSON returned in a
request.
This function is used as the update-function to
`mastodon-tl--init-sync', which initializes a buffer for us and
provides the JSON data."
  ;; FIXME not tecnically an update-fun for init-sync, but just a simple way
  ;; to set up the empty buffer or else call the insert-fun. not sure if we cd
  ;; improve by eg calling init-sync in here, making this a real view function.
  (if (seq-empty-p data)
      (insert (mastodon-views-no-data-str view-name))
    (funcall insert-fun data)
    (goto-char (point-min)))
  ;; (when data
  ;; FIXME: this seems to trigger a new request, but ideally would run.
  ;; (mastodon-tl-goto-next-item))
  )


;;; LISTS

(defun mastodon-views-view-lists ()
  "Show the user's lists in a new buffer."
  (interactive)
  (mastodon-tl--init-sync "lists" "lists"
                          'mastodon-views--insert-lists
                          nil nil nil
                          "your lists"
                          "C - create a list\n D - delete a list\
     \n A/R - add/remove account from a list\
     \n E - edit a list\n n/p - go to next/prev item")
  (with-current-buffer "*mastodon-lists*"
    (use-local-map mastodon-views--view-lists-keymap)))

(defun mastodon-views--insert-lists (json)
  "Insert the user's lists from JSON."
  (mastodon-views--minor-view
   "lists"
   #'mastodon-views--print-list-set
   json))

(defun mastodon-views--print-list-set (lists)
  "Print each account plus a separator for each list in LISTS."
  (cl-loop for x in lists
           do (progn
                (mastodon-views--print-list-accounts x)
                (insert (propertize (concat " " mastodon-tl--horiz-bar "\n\n")
                                    'face 'success)))))

(defun mastodon-views--print-list-accounts (list)
  "Insert the accounts in list named LIST, an alist."
  (let-alist list
    (let* ((accounts (mastodon-views--accounts-in-list .id)))
      (insert
       (propertize .title
                   'byline t ; so we nav here
                   'item-id "0" ; so we nav here
                   'item-type 'list
                   'help-echo "RET: view list timeline, d: delete this list, \
a: add account to this list, r: remove account from this list"
                   'list t
                   'face 'link
                   'keymap mastodon-views--list-name-keymap
                   'list-name .title
                   'list-id .id)
       (propertize (format " [replies: %s, exclusive %s]"
                           .replies_policy
                           (when (eq t .exclusive) "true"))
                   'face 'mastodon-toot-docs-face)
       (propertize "\n\n"
                   'list t
                   'keymap mastodon-views--list-name-keymap
                   'list-name .title
                   'list-id .id)
       (propertize
        (mapconcat #'mastodon-search--propertize-user accounts
                   " ")
        'list t
        'keymap mastodon-views--list-name-keymap
        'list-name .title
        'list-id .id)))))

(defun mastodon-views--get-users-lists ()
  "Get the list of the user's lists from the server."
  (let ((url (mastodon-http--api "lists")))
    (mastodon-http--get-json url)))

(defun mastodon-views--get-lists-names ()
  "Return a list of the user's lists' names."
  (let ((lists (mastodon-views--get-users-lists)))
    (mastodon-tl--map-alist 'title lists)))

(defun mastodon-views--get-list-by-name (name)
  "Return the list data for list with NAME."
  (let* ((lists (mastodon-views--get-users-lists)))
    (cl-loop for list in lists
             if (string= (alist-get 'title list) name)
             return list)))

(defun mastodon-views--get-list-id (name)
  "Return id for list with NAME."
  (let ((list (mastodon-views--get-list-by-name name)))
    (alist-get 'id list)))

(defun mastodon-views--get-list-name (id)
  "Return name of list with ID."
  (let* ((url (mastodon-http--api (format "lists/%s" id)))
         (response (mastodon-http--get-json url)))
    (alist-get 'title response)))

(defun mastodon-views-edit-list-at-point ()
  "Edit list at point."
  (interactive)
  (let ((id (mastodon-tl--property 'list-id :no-move)))
    (mastodon-views-edit-list id)))

(defun mastodon-views-edit-list (&optional id)
  "Prompt for a list and edit the name and replies policy.
If ID is provided, use that list."
  (interactive)
  (let* ((list-names (unless id (mastodon-views--get-lists-names)))
         (name-old (if id
                       (mastodon-tl--property 'list-name :no-move)
                     (completing-read "Edit list: " list-names)))
         (id (or id (mastodon-views--get-list-id name-old)))
         (name-choice (read-string "List name: " name-old))
         (replies-policy (completing-read "Replies policy: " ; give this a proper name
                                          '("followed" "list" "none")
                                          nil t nil nil "list"))
         (exclusive (if (y-or-n-p "Exclude items from home timeline? ")
                        "true"
                      "false"))
         (url (mastodon-http--api (format "lists/%s" id)))
         (response (mastodon-http--put url
                                       `(("title" . ,name-choice)
                                         ("replies_policy" . ,replies-policy)
                                         ("exclusive" . ,exclusive)))))
    (mastodon-http--triage response
                           (lambda (_)
                             (with-current-buffer response
                               (let* ((json (mastodon-http--process-json))
                                      (name-new (alist-get 'title json)))
                                 (message "list %s edited to %s!" name-old name-new)))
                             (when (mastodon-tl--buffer-type-eq 'lists)
                               (mastodon-views-view-lists))))))

(defun mastodon-views-view-timeline-list-at-point ()
  "View timeline of list at point."
  (interactive)
  (let ((list-id (mastodon-tl--property 'list-id :no-move)))
    (mastodon-views-view-list-timeline list-id)))

(defun mastodon-views-view-list-timeline (&optional id)
  "Prompt for a list and view its timeline.
If ID is provided, use that list."
  (interactive)
  (let* ((list-names (unless id (mastodon-views--get-lists-names)))
         (list-name (unless id (completing-read "View list: " list-names)))
         (id (or id (mastodon-views--get-list-id list-name)))
         (endpoint (format "timelines/list/%s" id))
         (name (mastodon-views--get-list-name id))
         (buffer-name (format "list-%s" name)))
    (mastodon-tl--init buffer-name endpoint
                       'mastodon-tl--timeline nil
                       `(("limit" . ,mastodon-tl--timeline-posts-count)))))

(defun mastodon-views-create-list ()
  "Create a new list.
Prompt for name and replies policy."
  (interactive)
  (let* ((title (read-string "New list name: "))
         (replies-policy
          (completing-read "Replies policy: " ; give this a proper name
                           '("followed" "list" "none")
                           nil t nil nil "list")) ; default
         (exclusive (when (y-or-n-p "Exclude items from home timeline? ")
                      "true"))
         (response (mastodon-http--post
                    (mastodon-http--api "lists")
                    `(("title" . ,title)
                      ("replies_policy" . ,replies-policy)
                      ("exclusive" . ,exclusive)))))
    (mastodon-views--list-action-triage
     response "list %s created!" title)))

(defun mastodon-views-delete-list-at-point ()
  "Delete list at point."
  (interactive)
  (let ((id (mastodon-tl--property 'list-id :no-move)))
    (mastodon-views-delete-list id)))

(defun mastodon-views-delete-list (&optional id)
  "Prompt for a list and delete it.
If ID is provided, delete that list."
  (interactive)
  (let* ((list-names (unless id (mastodon-views--get-lists-names)))
         (name (if id
                   (mastodon-views--get-list-name id)
                 (completing-read "Delete list: " list-names)))
         (id (or id (mastodon-views--get-list-id name)))
         (url (mastodon-http--api (format "lists/%s" id))))
    (when (y-or-n-p (format "Delete list %s?" name))
      (let ((response (mastodon-http--delete url)))
        (mastodon-views--list-action-triage
         response "list %s deleted!" name)))))

(defun mastodon-views--get-users-followings ()
  "Return the list of followers of the logged in account."
  (let* ((id (mastodon-auth--get-account-id))
         (url (mastodon-http--api (format "accounts/%s/following" id))))
    (mastodon-http--get-json url '(("limit" . "80"))))) ; max 80 accounts

(defun mastodon-views-add-account-to-list-at-point ()
  "Prompt for account and add to list at point."
  (interactive)
  (let ((id (mastodon-tl--property 'list-id :no-move)))
    (mastodon-views-add-account-to-list id)))

(defun mastodon-views-add-account-to-list (&optional id account-id handle)
  "Prompt for a list and for an account, add account to list.
If ID is provided, use that list.
If ACCOUNT-ID and HANDLE are provided use them rather than prompting."
  (interactive)
  (let* ((list-prompt (if handle
                          (format "Add %s to list: " handle)
                        "Add account to list: "))
         (list-name (if id
                        (mastodon-tl--property 'list-name :no-move)
                      (completing-read list-prompt
                                       (mastodon-views--get-lists-names) nil t)))
         (list-id (or id (mastodon-views--get-list-id list-name)))
         (followings (unless handle
                       (mastodon-views--get-users-followings)))
         (handles (unless handle
                    (mastodon-tl--map-alist-vals-to-alist
                     'acct 'id followings)))
         (account (or handle (completing-read "Account to add: "
                                              handles nil t)))
         (account-id (or account-id (alist-get account handles)))
         (url (mastodon-http--api (format "lists/%s/accounts" list-id)))
         (response (mastodon-http--post url `(("account_ids[]" . ,account-id)))))
    (mastodon-views--list-action-triage
     response "%s added to list %s!" account list-name)))

(defun mastodon-views-add-toot-account-at-point-to-list ()
  "Prompt for a list, and add the account of the toot at point to it."
  (interactive)
  (let* ((toot (mastodon-tl--property 'item-json))
         (account (mastodon-tl--field 'account toot))
         (account-id (mastodon-tl--field 'id account))
         (handle (mastodon-tl--field 'acct account)))
    (mastodon-views-add-account-to-list nil account-id handle)))

(defun mastodon-views-remove-account-from-list-at-point ()
  "Prompt for account and remove from list at point."
  (interactive)
  (let ((id (mastodon-tl--property 'list-id :no-move)))
    (mastodon-views-remove-account-from-list id)))

(defun mastodon-views-remove-account-from-list (&optional id)
  "Prompt for a list, select an account and remove from list.
If ID is provided, use that list."
  (interactive)
  (let* ((list-name (if id
                        (mastodon-tl--property 'list-name :no-move)
                      (completing-read "Remove account from list: "
                                       (mastodon-views--get-lists-names) nil t)))
         (list-id (or id (mastodon-views--get-list-id list-name)))
         (accounts (mastodon-views--accounts-in-list list-id))
         (handles (mastodon-tl--map-alist-vals-to-alist 'acct 'id accounts))
         (account (completing-read "Account to remove: " handles nil t))
         (account-id (alist-get account handles))
         (url (mastodon-http--api (format "lists/%s/accounts" list-id)))
         (args (mastodon-http--build-array-params-alist "account_ids[]" `(,account-id)))
         (response (mastodon-http--delete url args)))
    (mastodon-views--list-action-triage
     response "%s removed from list %s!" account list-name)))

(defun mastodon-views--list-action-triage (response &rest args)
  "Call `mastodon-http--triage' on RESPONSE and call message on ARGS."
  (mastodon-http--triage response
                         (lambda (_)
                           (when (mastodon-tl--buffer-type-eq 'lists)
                             (mastodon-views-view-lists))
                           (apply #'message args))))

(defun mastodon-views--accounts-in-list (list-id)
  "Return the JSON of the accounts in list with LIST-ID."
  (let* ((url (mastodon-http--api (format "lists/%s/accounts" list-id))))
    (mastodon-http--get-json url)))


;;; FOLLOW REQUESTS

(defun mastodon-views--insert-follow-requests (json)
  "Insert the user's current follow requests.
JSON is the data returned by the server."
  (mastodon-views--minor-view
   "follow requests"
   #'mastodon-views--insert-users-propertized-note
   json))

(defun mastodon-views-view-follow-requests ()
  "Open a new buffer displaying the user's follow requests."
  (interactive)
  (mastodon-tl--init-sync "follow-requests"
                          "follow_requests"
                          'mastodon-views--insert-follow-requests
                          nil
                          '(("limit" . "40")) ; server max is 80
                          :headers
                          "follow requests"
                          "a/j - accept/reject request at point\n\
 n/p - go to next/prev request")
  (mastodon-tl--goto-first-item)
  (with-current-buffer "*mastodon-follow-requests*"
    (use-local-map mastodon-views--view-follow-requests-keymap)))


;;; SCHEDULED TOOTS

;;;###autoload
(defun mastodon-views-view-scheduled-toots ()
  "Show the user's scheduled toots in a new buffer."
  (interactive)
  (mastodon-tl--init-sync "scheduled-toots"
                          "scheduled_statuses"
                          'mastodon-views--insert-scheduled-toots
                          nil nil nil
                          "your scheduled toots"
                          "n/p - prev/next\n r - reschedule\n\
 e/RET - edit toot\n c - cancel")
  (with-current-buffer "*mastodon-scheduled-toots*"
    (use-local-map mastodon-views--scheduled-map)))

(defun mastodon-views--insert-scheduled-toots (json)
  "Insert the user's scheduled toots, from JSON."
  (mastodon-views--minor-view
   "scheduled toots"
   #'mastodon-views--insert-scheduled-toots-list
   json))

(defun mastodon-views--insert-scheduled-toots-list (scheduleds)
  "Insert scheduled toots in SCHEDULEDS."
  (mapc #'mastodon-views--insert-scheduled-toot scheduleds))

(defun mastodon-views--insert-scheduled-toot (toot)
  "Insert scheduled TOOT into the buffer."
  (let-alist toot
    (insert
     (propertize (concat (string-trim .params.text)
                         " | "
                         (mastodon-toot--iso-to-human .scheduled_at))
                 'byline t ; so we nav here
                 'item-type 'scheduled ; so we nav here
                 'face 'mastodon-toot-docs-face
                 'keymap mastodon-views--scheduled-map
                 'item-json toot
                 'id .id)
     "\n")))

(defun mastodon-views--get-scheduled-toots (&optional id)
  "Get the user's currently scheduled toots.
If ID, just return that toot."
  (let* ((endpoint (if id
                       (format "scheduled_statuses/%s" id)
                     "scheduled_statuses"))
         (url (mastodon-http--api endpoint)))
    (mastodon-http--get-json url)))

(defun mastodon-views-reschedule-toot ()
  "Reschedule the scheduled toot at point."
  (interactive)
  (mastodon-tl--do-if-item
   (mastodon-toot-schedule-toot :reschedule)))

(defun mastodon-views-copy-scheduled-toot-text ()
  "Copy the text of the scheduled toot at point."
  (interactive)
  (let* ((toot (mastodon-tl--property 'toot :no-move))
         (params (alist-get 'params toot))
         (text (alist-get 'text params)))
    (kill-new text)))

(defun mastodon-views-cancel-scheduled-toot (&optional id no-confirm)
  "Cancel the scheduled toot at point.
ID is that of the scheduled toot to cancel.
NO-CONFIRM means there is no ask or message, there is only do."
  (interactive)
  (mastodon-tl--do-if-item
   (when (or no-confirm
             (y-or-n-p "Cancel scheduled toot?"))
     (let* ((id (or id (mastodon-tl--property 'id :no-move)))
            (url (mastodon-http--api (format "scheduled_statuses/%s" id)))
            (response (mastodon-http--delete url)))
       (mastodon-http--triage response
                              (lambda (_)
                                (mastodon-views-view-scheduled-toots)
                                (unless no-confirm
                                  (message "Toot cancelled!"))))))))

(defun mastodon-views-edit-scheduled-as-new ()
  "Edit scheduled status as new toot."
  (interactive)
  (mastodon-tl--do-if-item
   (let* ((toot (mastodon-tl--property 'scheduled-json :no-move))
          (id (mastodon-tl--property 'id :no-move))
          (scheduled (alist-get 'scheduled_at toot)))
     (let-alist (alist-get 'params toot)
       ;; TODO: preserve polls
       ;; (poll (alist-get 'poll params))
       (mastodon-toot--compose-buffer nil .in_reply_to_id nil .text :edit)
       (goto-char (point-max))
       ;; adopt properties from scheduled toot:
       (mastodon-toot--set-toot-properties
        .in_reply_to_id .visibility .spoiler_text .language
        scheduled id (alist-get 'media_attachments toot))))))


;;; FILTERS

;;;###autoload
(defun mastodon-views-view-filters ()
  "View the user's filters in a new buffer."
  (interactive)
  (mastodon-tl--init-sync "filters" "filters"
                          'mastodon-views--insert-filters
                          nil nil nil
                          "current filters"
                          "c/u - create/update filter | d/k - delete filter\
 at point\n a/r/U - add/remove/Update filter keyword\n\
 n/p - next/prev filter" "v2")
  (with-current-buffer "*mastodon-filters*"
    (use-local-map mastodon-views--view-filters-keymap)))

(defun mastodon-views--insert-filters (json)
  "Insert a filter string plus a blank line.
JSON is the filters data."
  (mapc #'mastodon-views--insert-filter json))

(require 'table)

(defun mastodon-views--insert-filter-kws (kws)
  "Insert filter keywords KWS."
  (insert "\n")
  (let ((beg (point))
        (table-cell-horizontal-chars (if (char-displayable-p ?–)
                                         "–"
                                       "-"))
        (whole-str "whole words only:"))
    (insert (concat "Keywords: | " whole-str "\n"))
    (cl-loop for kw in kws
             do (let ((whole (if (eq :json-false (alist-get 'whole_word kw))
                                 "nil"
                               "t")))
                  (insert
                   (propertize (concat
                                (format "\"%s\" | %s\n"
                                        (alist-get 'keyword kw) whole))
                               'kw-id (alist-get 'id kw)
                               'item-json kw
                               'mastodon-tab-stop t
                               'whole-word whole))))
    ;; table display of kws:
    (table-capture beg (point) "|" "\n" nil (+ 2 (length whole-str)))
    (table-justify-column 'center)
    (table-forward-cell) ;; col 2
    (table-justify-column 'center)
    (mastodon-views--end-of-table)))

(defun mastodon-views--end-of-table ()
  "Go to end of table."
  (while (re-search-forward ;; goto end of table:
          (concat table-cell-horizontal-chars
                  (make-string 1 table-cell-intersection-char)
                  "\n")
          nil :no-error)))

(defun mastodon-views--insert-filter (filter)
  "Insert a single FILTER."
  (let-alist filter
    (insert
     ;; FIXME: awful hack to fix nav: exclude horiz-bar from propertize then
     ;; propertize rest of the filter text. if we add only byline prop to
     ;; title, point will move to end of title, because at that byline-prop
     ;; change, item-type prop is present.
     (mastodon-tl--set-face
      (concat "\n " mastodon-tl--horiz-bar "\n ")
      'success)
     (propertize
      (concat
       ;; heading:
       (mastodon-tl--set-face
        (concat (upcase .title) " " "\n "
                mastodon-tl--horiz-bar "\n")
        'success)
       ;; context:
       (concat "Context: " (mapconcat #'identity .context ", "))
       ;; type (warn or hide):
       (concat "\nType: " .filter_action))
      'item-json filter
      'byline t
      'item-id .id
      'filter-title .title
      'item-type 'filter))
    ;; terms list:
    (when .keywords ;; poss to have no keywords
      (mastodon-views--insert-filter-kws .keywords))))

(defvar mastodon-views--filter-types
  '("home" "notifications" "public" "thread" "profile"))

(defun mastodon-views-create-filter (&optional id title context type terms)
  "Create a filter for a word.
Prompt for a context, must be a list containting at least one of \"home\",
\"notifications\", \"public\", \"thread\".
Optionally, provide ID, TITLE, CONTEXT, TYPE, and TERMS to update a filter."
  (interactive)
  ;; ID non-nil = we are updating
  (let* ((url (mastodon-http--api-v2
               (if id (format "filters/%s" id) "filters")))
         (title (or title (read-string "Filter name: ")))
         (terms (or terms
                    (read-string "Terms to filter (comma or space separated): ")))
         (terms-split (split-string terms "[, ]"))
         (terms-processed
          (if (not terms) ;; well actually it is poss to have no terms
              (user-error "You must select at least one term")
            (mastodon-http--build-array-params-alist
             "keywords_attributes[][keyword]" terms-split)))
         (warn-or-hide
          (or type (completing-read "Warn (like CW) or hide? "
                                    '("warn" "hide") nil :match)))
         ;; TODO: display "home (and lists)" but just use "home" for API
         (contexts
          (or context (completing-read-multiple
                       "Filter contexts [TAB for options, comma separated]: "
                       mastodon-views--filter-types nil :match)))
         (contexts-processed
          (if (not contexts)
              (user-error "You must select at least one context")
            (mastodon-http--build-array-params-alist "context[]" contexts)))
         (params (append `(("title" . ,title)
                           ("filter_action" . ,warn-or-hide))
                         terms-processed
                         contexts-processed))
         (resp (if id
                   (mastodon-http--put url params)
                 (mastodon-http--post url params))))
    (mastodon-views--filters-triage
     resp
     (message "Filter %s %s!" title (if id "updated" "created")))))

(defun mastodon-views-update-filter ()
  "Update filter at point."
  (interactive)
  (if (not (eq 'filter (mastodon-tl--property 'item-type)))
      (user-error "No filter at point?")
    (let* ((filter (mastodon-tl--property 'item-json))
           (id (mastodon-tl--property 'item-id))
           (name (read-string "Name: " (alist-get 'title filter)))
           (contexts (completing-read-multiple
                      "Filter contexts [TAB for options, comma separated]: "
                      mastodon-views--filter-types nil :match
                      (mapconcat #'identity
                                 (alist-get 'context filter) ",")))
           (type (completing-read "Warn (like CW) or hide? "
                                  '("warn" "hide") nil :match
                                  (alist-get 'type filter)))
           (terms (read-string "Terms to add (comma or space separated): ")))
      (mastodon-views-create-filter id name contexts type terms))))

(defun mastodon-views-delete-filter ()
  "Delete filter at point."
  (interactive)
  (let* ((id (mastodon-tl--property 'item-id :no-move))
         (title (mastodon-tl--property 'filter-title :no-move))
         (url (mastodon-http--api-v2 (format "filters/%s" id))))
    (if (not (eq 'filter (mastodon-tl--property 'item-type)))
        (user-error "No filter at point?")
      (when (y-or-n-p (format "Delete filter %s? " title))
        (let ((resp (mastodon-http--delete url)))
          (mastodon-views--filters-triage
           resp
           (message "Filter \"%s\" deleted!" title)))))))

(defun mastodon-views--get-filter-kw (&optional id)
  "GET filter with ID."
  (let* ((id (or id (mastodon-tl--property 'kw-id :no-move)))
         (url (mastodon-http--api-v2 (format "filters/keywords/%s" id)))
         (resp (mastodon-http--get-json url)))
    resp))

(defun mastodon-views-update-filter-kw ()
  "Update filter keyword.
Prmopt to change the term, and the whole words option.
When t, whole words means only match whole words."
  (interactive)
  (if (not (eq 'filter (mastodon-tl--property 'item-type)))
      (user-error "No filter at point?")
    (let* ((kws (alist-get 'keywords
                           (mastodon-tl--property 'item-json :no-move)))
           (alist (mastodon-tl--map-alist-vals-to-alist 'keyword 'id kws))
           (choice (completing-read "Update keyword: " alist))
           (updated (read-string "Keyword: " choice))
           (whole-word (if (y-or-n-p "Match whole words only? ")
                           "true"
                         "false"))
           (params `(("keyword" . ,updated)
                     ("whole_word" . ,whole-word)))
           (id (cdr (assoc choice alist #'string=)))
           (url (mastodon-http--api-v2 (format "filters/keywords/%s" id)))
           (resp (mastodon-http--put url params)))
      (mastodon-views--filters-triage resp
                        (format "Keyword %s updated!" updated)))))

(defun mastodon-views--filters-triage (resp msg-str)
  "Triage filter action response RESP, reload filters, message MSG-STR."
  (mastodon-http--triage
   resp
   (lambda (_resp)
     (when (mastodon-tl--buffer-type-eq 'filters)
       (mastodon-views-view-filters))
     (message msg-str))))

(defun mastodon-views-add-filter-kw ()
  "Add a keyword to filter at point."
  (interactive)
  (if (not (eq 'filter (mastodon-tl--property 'item-type)))
      (user-error "No filter at point?")
    (let* ((kw (read-string "Keyword: "))
           (id (mastodon-tl--property 'item-id :no-move))
           (whole-word (if (y-or-n-p "Match whole words only? ")
                           "true"
                         "false"))
           (params `(("keyword" . ,kw)
                     ("whole_word" . ,whole-word)))
           (url (mastodon-http--api-v2 (format "filters/%s/keywords" id)))
           (resp (mastodon-http--post url params)))
      (mastodon-views--filters-triage resp
                        (format "Keyword %s added!" kw)))))

(defun mastodon-views-remove-filter-kw ()
  "Remove keyword from filter at point."
  (interactive)
  (if (not (eq 'filter (mastodon-tl--property 'item-type)))
      (user-error "No filter at point?")
    (let* ((kws (alist-get 'keywords
                           (mastodon-tl--property 'item-json :no-move)))
           (alist (mastodon-tl--map-alist-vals-to-alist 'keyword 'id kws))
           (choice (completing-read "Remove keyword: " alist))
           (id (cdr (assoc choice alist #'string=)))
           (url (mastodon-http--api-v2 (format "filters/keywords/%s" id)))
           (resp (mastodon-http--delete url)))
      (mastodon-views--filters-triage resp (format "Keyword %s removed!" choice)))))


;;; FOLLOW SUGGESTIONS
;; No pagination: max 80 results

(defun mastodon-views-view-follow-suggestions ()
  "Display a buffer of suggested accounts to follow."
  (interactive)
  (mastodon-tl--init-sync "follow-suggestions"
                          "suggestions"
                          'mastodon-views--insert-follow-suggestions
                          nil
                          '(("limit" . "80")) ; server max
                          nil
                          "suggested accounts")
  (with-current-buffer "*mastodon-follow-suggestions*"
    (use-local-map mastodon-views--follow-suggestions-map)))

(defun mastodon-views--insert-follow-suggestions (json)
  "Insert follow suggestions into buffer.
JSON is the data returned by the server."
  (mastodon-views--minor-view
   "suggested accounts"
   #'mastodon-views--insert-users-propertized-note
   json))

(defun mastodon-views--insert-users-propertized-note (json)
  "Insert users list into the buffer, including profile note.
JSON is the users list data."
  (mastodon-search--insert-users-propertized json :note))


;;; INSTANCES

(defun mastodon-views-view-own-instance (&optional brief)
  "View details of your own instance.
BRIEF means show fewer details."
  (interactive)
  (mastodon-views-view-instance-description :user brief))

(defun mastodon-views-view-own-instance-brief ()
  "View brief details of your own instance."
  (interactive)
  (mastodon-views-view-instance-description :user :brief))

(defun mastodon-views-view-instance-description-brief ()
  "View brief details of the instance the current post's author is on."
  (interactive)
  (mastodon-views-view-instance-description nil :brief))

(defun mastodon-views--get-instance-url (url username &optional instance)
  "Return an instance base url from a user account URL.
USERNAME is the name to cull.
If INSTANCE is given, use that."
  (let ((base (url-basepath url)))
    (cond (instance (concat "https://" instance))
          ;; pleroma URL is https://instance.com/users/username
          ((string-suffix-p "users/" base)
           (string-remove-suffix "/users/"
                                 base))
          ;; lemmy URL is https://instance.com/u/username
          ((string-suffix-p "u/" base)
           (string-remove-suffix "/u/"
                                 base))
          ;; friendica is https://instance.com/profile/user
          ((string-suffix-p "profile/" base)
           (string-remove-suffix "/profile/"
                                 base))
          ;; snac is https://instance.com/user
          ((not (string-match-p "@" url))
           ;; cull trailing slash:
           (string-trim-right base "/"))
          ;; mastodon is https://instance.com/@user
          (t
           (string-remove-suffix (concat "/@" username)
                                 url)))))

(defun mastodon-views--get-own-instance ()
  "Return JSON of `mastodon-active-user's instance."
  (mastodon-http--get-json
   (mastodon-http--api "instance" "v2") nil nil :vector))

(defun mastodon-views-view-instance-description
    (&optional user brief instance server)
  "View the details of the instance the current post's author is on.
USER means to show the instance details for the logged in user.
BRIEF means to show fewer details.
INSTANCE is an instance domain name.
SERVER, a keyword, should be the name of a non-masto server, e.g.
:misskey, :lemmy.
You can also view the software an instance uses by calling
`mastodon-tl-nodeinfo-for-toot' on a toot."
  (interactive)
  (if user
      (let ((response (mastodon-views--get-own-instance)))
        (mastodon-views--instance-response-fun response brief instance))
    (mastodon-tl--do-if-item
     (let* ((toot (or (and (mastodon-tl--profile-buffer-p)
                           (mastodon-tl--property 'profile-json)) ; either profile
                      (mastodon-tl--property 'item-json))) ; or toot or user listing
            (reblog (alist-get 'reblog toot))
            (account (or (alist-get 'account reblog)
                         (alist-get 'account toot)
                         toot)) ; else `toot' is already an account listing.
            ;; we may be at toots/boosts/users in a profile buffer.
            ;; profile-json is a defacto test for if point is on the profile
            ;; details at the top of a profile buffer.
            (profile-note-p (and (mastodon-tl--profile-buffer-p)
                                 ;; only call this in profile buffers:
                                 (mastodon-tl--property 'profile-json)))
            (url (if profile-note-p
                     (alist-get 'url toot) ; profile description
                   (alist-get 'url account)))
            (username (if profile-note-p
                          (alist-get 'username toot) ;; profile
                        (alist-get 'username account)))
            (instance (mastodon-views--get-instance-url url username instance)))
       (pcase server
         (:misskey
          (let* ((params `(("detail" . ,(or brief t))))
                 (headers '(("Content-Type" . "application/json")))
                 (url (concat instance "/api/meta"))
                 (response
                  (with-current-buffer (mastodon-http--post url params headers t :json)
                    (mastodon-http--process-response))))
            (mastodon-views--instance-response-fun response brief instance :misskey)))
         (:lemmy
          (let ((response
                 (mastodon-http--get-json
                  (concat instance "/api/v3/site") nil nil :vector)))
            (mastodon-views--instance-response-fun response brief instance :lemmy)))
         (_
          (let ((response
                 (mastodon-http--get-json
                  (concat instance "/api/v1/instance") nil nil :vector)))
            ;; if non-misskey attempt errors, try misskey/lemmy instance:
            ;; akkoma i guess should not error here.
            (cond
             ((eq 'error (caar response))
              (mastodon-views-instance-desc-misskey))
             ((not response)
              (mastodon-views-instance-desc-lemmy))
             (t
              (mastodon-views--instance-response-fun response brief instance))))))))))

(defun mastodon-views-instance-desc-misskey (&optional user brief instance)
  "Show instance description for a misskey/firefish server.
USER, BRIEF, and INSTANCE are all for
`mastodon-views-view-instance-description', which see."
  (interactive)
  (mastodon-views-view-instance-description user brief instance :misskey))

(defun mastodon-views-instance-desc-lemmy (&optional user brief instance)
  "Show instance description for a lemmy server.
USER, BRIEF, and INSTANCE are all for
`mastodon-views-view-instance-description', which see."
  (interactive)
  (mastodon-views-view-instance-description user brief instance :lemmy))

(defun mastodon-views--instance-response-fun (response brief instance
                                         &optional server)
  "Display instance description RESPONSE in a new buffer.
BRIEF means to show fewer details.
INSTANCE is the instance were are working with.
SERVER means the instance is a non-masto (Misskey, Lemmy) server."
  (when response
    (let* ((domain (url-file-nondirectory instance))
           (buf (get-buffer-create
                 (format "*mastodon-instance-%s*" domain))))
      (with-mastodon-buffer buf #'special-mode :other-window
        (if server ;; misskey, lemmy:
            (mastodon-views--insert-json response)
          (condition-case nil
              (progn
                (when brief
                  (setq response
                        (list (assoc 'uri response)
                              (assoc 'title response)
                              (assoc 'short_description response)
                              (assoc 'email response)
                              (cons 'contact_account
                                    (list
                                     (assoc 'username
                                            (assoc 'contact_account response))))
                              (assoc 'rules response)
                              (assoc 'stats response))))
                (mastodon-views--print-json-keys response)
                (mastodon-tl--set-buffer-spec (buffer-name buf) "instance" nil)
                (goto-char (point-min)))
            (error ; just insert the raw response:
             (mastodon-views--insert-json response))))))))

(defun mastodon-views--insert-json (response)
  "Insert raw JSON RESPONSE in current buffer."
  (let ((inhibit-read-only t))
    (erase-buffer)
    (insert (prin1-to-string response))
    (pp-buffer)
    (goto-char (point-min))))

(defun mastodon-views--format-key (el pad)
  "Format a key of element EL, a cons, with PAD padding."
  (format (concat "%-"
                  (number-to-string pad)
                  "s: ")
          (propertize (prin1-to-string (car el))
                      'face '(:underline t))))

(defun mastodon-views--print-json-keys (response &optional ind)
  "Print the JSON keys and values in RESPONSE.
IND is the optional indentation level to print at."
  (let* ((cars (mapcar (lambda (x) (symbol-name (car x)))
                       response))
         (pad (1+ (apply #'max (mapcar #'length cars)))))
    (while response
      (let ((el (pop response)))
        (cond
         ((and (vectorp (cdr el)) ; vector of alists (fields, instance rules):
               (not (seq-empty-p (cdr el)))
               (consp (seq-elt (cdr el) 0)))
          (insert (mastodon-views--format-key el pad)
                  "\n\n")
          (seq-do #'mastodon-views--print-instance-rules-or-fields (cdr el))
          (insert "\n"))
         ((and (vectorp (cdr el)) ; vector of strings (media types):
               (not (seq-empty-p (cdr el)))
               (< 1 (seq-length (cdr el)))
               (stringp (seq-elt (cdr el) 0)))
          (when ind (indent-to ind))
          (insert (mastodon-views--format-key el pad)
                  "\n"
                  (seq-mapcat
                   (lambda (x) (concat x ", "))
                   (cdr el) 'string)
                  "\n\n"))
         ((consp (cdr el)) ; basic nesting:
          (when ind (indent-to ind))
          (insert (mastodon-views--format-key el pad)
                  "\n\n")
          (mastodon-views--print-json-keys
           (cdr el) (if ind (+ ind 4) 4)))
         (t ; basic handling of raw booleans:
          (let ((val (cond ((eq (cdr el) :json-false)
                            "no")
                           ((eq (cdr el) t)
                            "yes")
                           (t
                            (cdr el)))))
            (when ind (indent-to ind))
            (insert (mastodon-views--format-key el pad)
                    " "
                    (mastodon-views--newline-if-long (cdr el))
                    ;; only send strings to --render-text (for hyperlinks):
                    (mastodon-tl--render-text
                     (if (stringp val) val (prin1-to-string val)))
                    "\n"))))))))

(defun mastodon-views--print-instance-rules-or-fields (alist)
  "Print ALIST of instance rules or contact account or emoji fields."
  (let-alist alist
    (let ((key (or .id .name .shortcode))
          (value (or .text .value .url)))
      (indent-to 4)
      (insert (format "%-5s: "
                      (propertize key 'face '(:underline t)))
              (mastodon-views--newline-if-long value)
              (format "%s" (mastodon-tl--render-text
                            value))
              "\n"))))

(defun mastodon-views--newline-if-long (el)
  "Return a newline string if the cdr of EL is over 50 characters long."
  (let ((rend (if (stringp el) (mastodon-tl--render-text el) el)))
    (if (and (sequencep rend)
             (< 50 (length rend)))
        "\n"
      "")))

;;; COLLECTIONS

;; collections are sortable in the web UI but not via the API.
;; sort: date added, last active, most followers, alphabetical

(defun mastodon-views-get-collection (id)
  "Return collection with ID."
  (let ((url (mastodon-http--api
              (format "collections/%s" id))))
    (mastodon-http--get-json url)))

(defun mastodon-views-get-account-collections (id)
  "Return collections for account with ID."
  (let ((url (mastodon-http--api
              (format "accounts/%s/collections" id))))
    (alist-get 'collections
               (mastodon-http--get-json url))))

(defun mastodon-views-current-account-collections ()
  "Return collections featuring `mastodon-active-user'."
  (let* ((id (alist-get 'id mastodon-profile-credential-account))
         (url (mastodon-http--api
               (format "accounts/%s/in_collections" id))))
    (alist-get 'collections
               (mastodon-http--get-json url))))

(defun mastodon-views-account-to-collection (account-id coll-id)
  "Add ACCOUNT-ID to collection with COLL-ID."
  (let* ((url (mastodon-http--api
               (format "collections/%s/items" coll-id)))
         (params `(("account_id" . ,account-id))))
    (mastodon-http--post url params)))

(defun mastodon-views-account-from-collection (coll-id item-id)
  "Remove account ITEM-ID from coll COLL-ID.
Makes a DELETE request."
  (let ((url (mastodon-http--api
              (format "collections/%s/items/%s"
                      coll-id item-id))))
    (mastodon-http--delete url)))

(defun mastodon-views-post-new-collection (name &optional desc tag sensitive discoverable)
  ;; TODO: language account_ids
  "POST a new collection with NAME to the server.
Optionally specify DESC, a description, and TAG, a hashtag.
SENSITIVE means mark the collection as sensitive.
DISCOVERABLE means mark the collection as discoverable.
If the latter is not given, the collection will not be visible to others
on the user's profile, or in search results."
  (let ((url (mastodon-http--api "collections"))
        (params `(("name" . ,name)
                  ,@(when desc `(("description" . ,desc)))
                  ,@(when tag `(("tag_name" . ,tag)))
                  ("discoverable" . ,(if discoverable "true" "false"))
                  ("sensitive"    . ,(if sensitive "true" "false")))))
    (mastodon-http--post url params)))

(defun mastodon-views-patch-collection (id
                          &optional name desc tag lang sensitive discoverable)
  "Send a PATCH request for a collection.
ID is for the collection.
NAME is the collection name.
DESC is description.
TAG is a hashtag, including #.
LANG is language, two letter code.
SENSITIVE and DISCOVERABLE are JSON booleans."
  (let ((url (mastodon-http--api (format "collections/%s" id)))
        (params `(,@(when name `(("name" . ,name)))
                  ,@(when desc `(("description" . ,desc)))
                  ,@(when tag  `(("tag_name" . ,tag)))
                  ,@(when lang `(("language" . ,lang)))
                  ,@(when sensitive `(("sensitive" . ,sensitive)))
                  ,@(when discoverable `(("discoverable" . ,discoverable))))))
    (mastodon-http--patch url params :json)))

(defun mastodon-views-post-revoke-inclusion (coll-id item-id)
  "POST request to revoke own inclusion in a collection.
COLL-ID is of the collection, ITEM-ID is the item to revoke."
  (let ((url (mastodon-http--api
              (format "collections/%s/items/%s/revoke" coll-id item-id))))
    (mastodon-http--post url)))

(defun mastodon-views-del-collection (id)
  "Send request to DELETE collection with ID to server."
  (let ((url (mastodon-http--api (format "collections/%s" id))))
    (mastodon-http--delete url)))

(defun mastodon-views--insert-collection (json)
  "Insert the collection from JSON."
  (if (not json)
      (mastodon-views-no-data-str "collection")
    (let-alist json
      ;; add coll data to buffer-spec:
      (plist-put mastodon-tl--buffer-spec
                 'collection json)
      (mastodon-search--insert-heading
       (concat "collection ".collection.name))
      ;; (setq test-coll .collection)
      ;; FIXME: in collection view, web UI:
      ;; - collection is sharable (ie copy URL, need to store coll JSON somewhere)
      ;; - coll is editable (edit details, need keymap, & instructions str?)
      (mastodon-profile--pretty-table
       #'mastodon-profile--insert-fields
       nil
       `(("topic" . ,(mastodon-tl--render-base-tag .collection.tag nil))
         ("by" . ,(mastodon-search-propertize-user-handle
                   (alist-get 'username (car .accounts))))
         ("desc" . ,.collection.description)
         ("items" . ,(number-to-string .collection.item_count))))
      (insert "\n")
      ;; FIXME: confirm if first acct is owner?
      (mastodon-views--insert-users-propertized-note (cdr .accounts)))))

(defun mastodon-views-read-account-collection (json &optional return-id)
  "Read a collection by name and return its data.
JSON is the profile data to get collections for.
If RETURN-ID, return only the collection's ID."
  (let* ((id (alist-get 'id json))
         (colls (mastodon-views-get-account-collections id)))
    (if (not colls)
        (user-error "No collections by this user found")
      (mastodon-views-read-collection colls return-id))))

(defun mastodon-views-read-collection (colls &optional return-id)
  "Read a collection in COLLS and return its data.
If RETURN-ID, return only the collection's ID."
  (let* ((cands (cl-loop for x in colls
                         collect (cons (alist-get 'name x)
                                       (alist-get 'id x))))
         (choice (completing-read "Collection: " cands nil :match)))
    (if return-id
        (alist-get choice cands nil nil #'string=)
      ;; return coll data:
      (cl-find-if
       (lambda (x)
         (string= choice
                  (alist-get 'name x)))
       colls))))

(defun mastodon-views-reload-collection ()
  "Reload current collection view."
  (interactive)
  (let* ((coll (mastodon-tl--buffer-property 'collection)))
    (if (not coll)
        (user-error "Not in a collection view")
      (mastodon-views-view-collection (alist-get 'collection coll)))))

(defvar mastodon-views-collection-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map mastodon-views-map)
    (define-key map (kbd "g") #'mastodon-views-reload-collection)
    map)
  "Keymap for viewing collections.")

(defun mastodon-views-view-collection* (buf id)
  "View collection with ID, set map in BUF."
  (mastodon-tl--init-sync
   buf (format "collections/%s" id)
   'mastodon-views--insert-collection)
  (with-current-buffer (format "*mastodon-%s*" buf)
    (use-local-map mastodon-views-collection-map)))

;;;###autoload
(defun mastodon-views-view-profile-collection ()
  "Prompt for a user profile collection and view it.
Must be called from a user's profile."
  (interactive)
  (if (not mastodon-profile--account)
      (user-error "Not in a profile view")
    (let* ((profile (mastodon-profile--profile-json))
           (coll (mastodon-views-read-account-collection profile))
           (buf (format "collection-%s" (alist-get 'name coll))))
      (mastodon-views-view-collection* buf (alist-get 'id coll)))))

(defun mastodon-views-view-collection (coll)
  "View collection COLL, json data."
  (let-alist coll
    (let ((buf (format "collection-%s" .name)))
      (mastodon-views-view-collection* buf .id))))

;;;###autoload
(defun mastodon-views-view-own-collection (&optional coll)
  "Prompt for a collection of yours and view it.
Optionally, view COLL, collection JSON data."
  (interactive)
  (let* ((colls (unless coll
                  (mastodon-views-get-account-collections
                   (alist-get 'id mastodon-profile-credential-account))))
         (coll (or coll (mastodon-views-read-collection colls)))
         (buf (format "collection-%s" (alist-get 'name coll))))
    (mastodon-views-view-collection* buf (alist-get 'id coll))))

;;;###autoload
(defun mastodon-views-collections-user-in ()
  "Prompt for a collection you are in and view it."
  (interactive)
  (let* ((colls (mastodon-views-current-account-collections))
         (coll (mastodon-views-read-collection colls)))
    (mastodon-tl--init-sync
     (format "collection-%s" (alist-get 'name coll))
     (format "collections/%s" (alist-get 'id coll))
     'mastodon-views--insert-collection)))

;;;###autoload
(defun mastodon-views-add-to-collection ()
  "Add account being viewed to a collection.
Must be called from a user's profile.
A Mastodon collection can contain max of 25 accounts, other servers
may handle up to 150.
Will error 422 if account already added.
Will error 403 if permission to add is lacking."
  ;; FIXME: ideally we could tirage and handle these errors
  ;; usually masto APIs don't error when trying to add something already
  ;; in something... sigh
  ;; FIXME: i was unable to add my own account using the API, but was able
  ;; to do so in the web UI...
  (interactive)
  (let* ((profile (mastodon-profile--profile-json)))
    (if (member (map-nested-elt profile '(feature_approval current_user))
                '("denied" "missing"))
        (user-error "You don't have permission to add this user to a collection")
      (let* ((colls (mastodon-views-get-account-collections
                     (alist-get 'id mastodon-profile-credential-account)))
             (coll (mastodon-views-read-collection colls))
             (resp (mastodon-views-account-to-collection (alist-get 'id profile)
                                           (alist-get 'id coll))))
        (mastodon-http--triage
         resp
         (lambda (_)
           (message "Account %s added to collection %s!"
                    (alist-get 'acct profile)
                    (alist-get 'name coll))))))))

(defun mastodon-views-remove-from-collection ()
  "Remove item at point from collection.
Must be called from a collection view."
  (interactive)
  (if (not (mastodon-tl--buffer-type-eq 'collection))
      (user-error "Not in a collection view"))
  (let* ((coll-id (car
                   (last
                    (split-string
                     (mastodon-tl--buffer-property 'endpoint)
                     "/"))))
         (account-id (alist-get 'id (mastodon-profile--item-json))))
    (if (not (eq 'user (mastodon-tl--property 'item-type :no-move)))
        (user-error "No item at point?")
      (let* ((data (plist-get mastodon-tl--buffer-spec 'collection))
             (account-data (cl-find-if
                            (lambda (x)
                              (string= account-id (alist-get 'id x)))
                            (alist-get 'accounts data)))
             (item-id
              (alist-get 'id
                         (cl-find-if
                          (lambda (x)
                            (string= account-id
                                     (alist-get 'account_id x)))
                          (map-nested-elt data '(collection items))))))
        (when (y-or-n-p
               (format "Remove item %s from collection?"
                       (alist-get 'acct account-data)))
          (let ((resp (mastodon-views-account-from-collection coll-id item-id)))
            (mastodon-http--triage
             resp
             (lambda (_)
               (mastodon-views-view-own-collection (alist-get 'collection data))
               (message "Account %s removed from collection %s!"
                        (alist-get 'acct account-data)
                        (map-nested-elt data '(collection name)))))))))))

;;;###autoload
(defun mastodon-views-create-collection ()
  "Create a new collection."
  (interactive)
  ;; TODO: check collection_limit, default max is 10
  (let* ((name (read-string "Collection name: "))
         (desc (read-string "Description [optional]: "))
         (tag (read-string "Tag [optional]: "))
         ;; ensure tag is prefixed #:
         (tag-sane (if (not (string-prefix-p "#" tag))
                       (format "#%s" tag)
                     tag))
         ;; TODO: user specifies sensitive/discoverable args, but default
         ;; to "true":
         (resp (mastodon-views-post-new-collection name desc tag-sane :sensitive :disco)))
    (mastodon-http--triage
     resp
     (lambda (resp)
       (let ((json (with-current-buffer resp
                     (mastodon-http--process-json))))
         (mastodon-views-view-own-collection (alist-get 'collection json))
         (message "Collection %s created!" name))))))

;; TODO: add account to coll from coll view
;; would need to be a search interface...

(defun mastodon-views-delete-collection ()
  "Delete the collection currently being viewed.
Must be called from a collection view buffer."
  (interactive)
  (if (not (mastodon-tl--buffer-type-eq 'collection))
      (user-error "Not in a collection view")
    (let* ((data (mastodon-tl--buffer-property 'collection))
           (id (map-nested-elt data '(collection id)))
           (name (map-nested-elt data '(collection name))))
      (when (y-or-n-p (format "Delete collection %s?" name))
        (let ((resp (mastodon-views-del-collection id)))
          (mastodon-http--triage
           resp
           (lambda (_)
             (message "Collection %s deleted!" name)
             (kill-current-buffer))))))))

;;;###autoload
(defun mastodon-views-revoke-collection-inclusion ()
  "Revoke your inclusion in a collection.
Must be called from a collection buffer.
You must be in the collection."
  (interactive)
  (if (not (mastodon-tl--buffer-type-eq 'collection))
      (user-error "Not in a collection view")
    (let* ((data (mastodon-tl--buffer-property 'collection))
           (self-item (cl-find-if
                       (lambda (x)
                         (string=
                          (alist-get 'id mastodon-profile-credential-account)
                          (alist-get 'account_id x)))
                       (map-nested-elt data '(collection items)))))
      (if (not self-item)
          (user-error "Looks like you're not in this collection")
        (when (y-or-n-p "Remove yourself from this collection?")
          (let ((resp (mastodon-views-post-revoke-inclusion
                       (map-nested-elt data '(collection id))
                       (alist-get 'id self-item))))
            (mastodon-http--triage
             resp
             (lambda (_)
               (message "Removed you from collection %s!"
                        (map-nested-elt data '(collection name)))))))))))

(defun mastodon-views-update-current-collection ()
  "Edit the collection being viewed if permitted."
  (interactive)
  (let ((coll (mastodon-tl--buffer-property 'collection)))
    (cond ((not coll)
           (user-error "Not in a collection view"))
          ((not (string= (alist-get 'id mastodon-profile-credential-account)
                         (map-nested-elt coll '(collection account_id))))
           (user-error "Not a collection you own"))
          (t
           (mastodon-views-update-collection (alist-get 'collection coll))))))

;;;###autoload
(defun mastodon-views-update-collection (&optional coll)
  "Prompt for a collection and edit it.
Optionally edit COLL, json data."
  (interactive)
  (let* ((colls (unless coll
                  (mastodon-views-get-account-collections
                   (alist-get 'id mastodon-profile-credential-account))))
         (coll (or coll (mastodon-views-read-collection colls))))
    (let-alist coll
      (let* ((name (read-string "Collection name: "
                                .name))
             (desc (read-string "Collection description: "
                                .description))
             (tag-raw (read-string "Tag [optional]: "
                                   .tag.name))
             ;; ensure tag is prefixed #:
             (tag (if (not (string-prefix-p "#" tag-raw))
                      (format "#%s" tag-raw)
                    tag-raw))
             (lang (alist-get
                    (completing-read
                     "Language for this toot [max 100 chars]: "
                     mastodon-iso-639-1
                     nil :match .language)
                    mastodon-iso-639-1 nil nil #'string=))
             (sensitive (completing-read
                         "Sensitive: "
                         '("true" "false")
                         nil :match nil nil (if (eq t .sensitive)
                                                "true"
                                              "false")))
             (disco (completing-read
                     "Discoverable [inc. on your profile]: "
                     '("true" "false")
                     nil :match
                     nil nil (if (eq t .discoverable)
                                 "true"
                               "false")))
             (resp (mastodon-views-patch-collection .id name desc tag lang sensitive disco)))
        (mastodon-http--triage
         resp
         (lambda (resp)
           (let ((json (with-current-buffer resp
                         (mastodon-http--process-json))))
             (mastodon-views-view-own-collection (alist-get 'collection json))
             (message "Collection %s updated!"
                      (map-nested-elt json '(collection name))))))))))

(provide 'mastodon-views)
;;; mastodon-views.el ends here
