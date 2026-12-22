;;; elfeed-web.el --- Web interface to Elfeed -*- lexical-binding: t; -*-

;; This is free and unencumbered software released into the public domain.

;; Author: Christopher Wellons <wellons@nullprogram.com>
;; Maintainer: Karthik Chikmagalur <karthik.chikmagalur@gmail.com>, Ihor Radchenko <yantar92@posteo.net>, Daniel Mendler <mail@daniel-mendler.de>
;; URL: https://github.com/emacs-elfeed/elfeed-web
;; Version: 4.1.0
;; Package-Requires: ((emacs "29.1") (compat "31") (elfeed "4.1.0") (simple-httpd "1.6"))
;; Keywords: network, hypermedia

;;; Commentary:

;; This is a very early work in progress.  The long-term goal is to
;; provide a web interface view of the database with optional remote
;; tag updating.  An AngularJS client accesses the database over a few
;; RESTful endpoints with JSON for serialization.

;; The IDs provided by RSS and Atom are completely arbitrary.  To avoid
;; ugly encoding issues they're normalized into short, unique,
;; alphanumeric codes called webids.  Both feeds and entries fall into
;; the same webid namespace so they share a single endpoint.

;; Endpoints:

;; /elfeed/<path>
;;     Serves the static HTML, JS, and CSS content.

;; /elfeed/content/<ref-id>
;;     Serves content from the content database (`elfeed-deref').

;; /elfeed/things/<webid>
;;     Serve up an elfeed-feed or elfeed-entry in JSON format.

;; /elfeed/search
;;     Accepts a q parameter which is an filter string to be parsed
;;     and handled by `elfeed-search-parse-filter'.

;; /elfeed/tags
;;     Accepts a PUT request to modify the tags of zero or more
;;     entries based on a JSON entry passed as the content.

;; /elfeed/update
;;     Accepts a time parameter.  If time < `elfeed-db-last-update',
;;     respond with time.  Otherwise don't respond until database
;;     updates (long poll).

;;; Code:

(require 'cl-lib)
(require 'compat)
(require 'json)
(require 'simple-httpd)
(require 'elfeed-db)
(require 'elfeed-search)

(defvar elfeed-web-enabled nil
  "If true, serve a web interface Elfeed with simple-httpd.")

(defvar elfeed-web-limit 512
  "Maximum number of entries to serve at once.")

(defvar elfeed-web-data-root (file-name-directory load-file-name)
  "Location of the static Elfeed web data files.")

(defvar elfeed-web-webid-map (make-hash-table :test 'equal)
  "Track the mapping between entries and IDs.")

(defvar elfeed-web-webid-seed
  (let ((items (list (random) (float-time) (emacs-pid) (system-name))))
    (secure-hash 'sha1 (format "%S" items)))
  "Used to make webids less predictable.")

(defun elfeed-web-make-webid (thing)
  "Compute a unique web ID for THING."
  (let* ((thing-id (prin1-to-string (aref thing 1)))
         (keyed (concat thing-id elfeed-web-webid-seed))
         (hash (base64-encode-string (secure-hash 'sha1 keyed nil nil t)))
         (no-slash (replace-regexp-in-string "/" "-" hash))
         (no-plus (replace-regexp-in-string "\\+" "_" no-slash))
         (webid (substring no-plus 0 8)))
    (setf (gethash webid elfeed-web-webid-map) thing)
    webid))

(defun elfeed-web-lookup (webid)
  "Lookup a thing by its WEBID."
  (let ((thing (gethash webid elfeed-web-webid-map)))
    (if thing
        thing
      (or (elfeed-db-visit (entry)
            (when (string= webid (elfeed-web-make-webid entry))
              (setf (gethash webid elfeed-web-webid-map)
                    (elfeed-db-return entry))))
          (cl-loop for feed hash-values of elfeed-db-feeds
                   when (string= (elfeed-web-make-webid feed) webid)
                   return (setf (gethash webid elfeed-web-webid-map) feed))))))

(defun elfeed-web-for-json (thing)
  "Prepare THING for JSON serialization."
  (cl-etypecase thing
    (elfeed-entry
     (list :webid        (elfeed-web-make-webid thing)
           :title        (elfeed-entry-title thing)
           :link         (elfeed-entry-link thing)
           :date         (* 1000 (elfeed-entry-date thing))
           :content      (let ((content (elfeed-entry-content thing)))
                           (and content (elfeed-ref-id content)))
           :contentType  (elfeed-entry-content-type thing)
           :enclosures   (or (mapcar #'car (elfeed-entry-enclosures thing)) [])
           :tags         (or (elfeed-entry-tags thing) [])
           :feed         (elfeed-web-for-json (elfeed-entry-feed thing))))
    (elfeed-feed
     (list :webid  (elfeed-web-make-webid thing)
           :url    (elfeed-feed-url thing)
           :title  (elfeed-feed-title thing)
           :author (elfeed-feed-author thing)))))

(httpd-servlet* elfeed/things/:webid application/json ()
  "Return a requested thing (entry or feed)."
  (princ (json-encode (elfeed-web-for-json (elfeed-web-lookup webid)))))

(httpd-servlet* elfeed/content/:ref text/html ()
  "Serve content-addressable content at REF."
  (let ((content (elfeed-deref (elfeed-ref--create :id ref))))
    (if content
        (princ content)
      (princ (json-encode '(:error 404)))
      (httpd-send-header t "application/json" 404))))

(httpd-servlet* elfeed/search application/json (q)
  "Perform a search operation with Q and return the results."
  (let* ((results ())
         (modified-q (format "#%d %s" elfeed-web-limit q))
         (filter (elfeed-search-parse-filter modified-q))
         (count 0))
    (elfeed-db-visit (entry feed)
      (when (elfeed-search-filter filter entry feed count)
        (push entry results)
        (incf count)))
    (princ
     (json-encode
      (cl-coerce
       (mapcar #'elfeed-web-for-json (nreverse results)) 'vector)))))

(defvar elfeed-web-waiting ()
  "Clients waiting for an update.")

(httpd-servlet* elfeed/update application/json (time)
  "Return the current :last-update time for the database. If a
time parameter is provided don't respond until the time has
advanced past it (long poll)."
  (let ((update-time (ffloor (elfeed-db-last-update))))
    (if (= update-time (ffloor (float (string-to-number (or time "")))))
        (push (httpd-discard-buffer) elfeed-web-waiting)
      (princ (json-encode update-time)))))

(httpd-servlet* elfeed/mark-all-read application/json ()
  "Marks all entries in the database as read (quick-and-dirty)."
  (elfeed-db-visit (e)
    (elfeed-untag e 'unread))
  (princ (json-encode t)))

(httpd-servlet* elfeed/tags application/json ()
  "Endpoint for adding and removing tags on zero or more entries.
Only PUT requests are accepted, and the content must be a JSON
object with any of these properties:

  add     : array of tags to be added
  remove  : array of tags to be removed
  entries : array of web IDs for entries to be modified

The current set of tags for each entry will be returned. If any web IDs
are not found, a 404 will be returned, listing the IDs under missing."
  (let* ((request (caar httpd-request))
         (content (cadr (assoc "Content" httpd-request)))
         (json (ignore-errors (json-read-from-string content)))
         (add (cdr (assoc 'add json)))
         (remove (cdr (assoc 'remove json)))
         (webids (cdr (assoc 'entries json)))
         (entries (cl-map 'list #'elfeed-web-lookup webids))
         (missing (cl-loop for w across webids
                           for e in entries
                           unless e
                           collect w))
         (status
          (cond
           ((not (equal request "PUT")) 405)
           ((null json) 400)
           (missing 404)
           (t 200))))
    (if (not (eql status 200))
        (progn
          (princ (json-encode `(:error ,status
                                ,@(when missing `(:missing ,missing)))))
          (httpd-send-header t "application/json" status))
      (cl-loop for entry in entries
               for webid = (elfeed-web-make-webid entry)
               do (apply #'elfeed-tag entry (cl-map 'list #'intern add))
               do (apply #'elfeed-untag entry (cl-map 'list #'intern remove))
               collect (cons webid (elfeed-entry-tags entry)) into result
               finally (princ (if result (json-encode result) "{}"))))))

(httpd-servlet elfeed text/plain (uri-path _ request)
  "Serve static files from `elfeed-web-data-root'."
  (let ((base "/elfeed/"))
    (if (< (length uri-path) (length base))
        (httpd-redirect t base)
      (let ((path (substring uri-path (1- (length base)))))
        (httpd-serve-root t elfeed-web-data-root path request)))))

(defun elfeed-web-update ()
  "Update waiting clients about database changes."
  (while elfeed-web-waiting
    (let ((proc (pop elfeed-web-waiting)))
      (ignore-errors
        (httpd-with-buffer proc "application/json"
          (princ (json-encode (ffloor (elfeed-db-last-update)))))))))

(defun elfeed-web-enabled (request)
  "Filter REQUEST, check if Elfeed web is disabled."
  (if (and (not elfeed-web-enabled)
           (string-prefix-p "/elfeed/" (cadar request)))
      '(("GET" "/error?status=403" "HTTP/1.1") ("Connection" "close"))
    request))

;;;###autoload
(defun elfeed-web-start ()
  "Start the Elfeed web interface server."
  (interactive)
  (httpd-start)
  (setq elfeed-web-enabled t))

(defun elfeed-web-stop ()
  "Stop the Elfeed web interface server."
  (interactive)
  (setq elfeed-web-enabled nil))

(add-hook 'elfeed-db-update-hook #'elfeed-web-update)
(add-hook 'httpd-filter-functions #'elfeed-web-enabled)

(provide 'elfeed-web)
;;; elfeed-web.el ends here
