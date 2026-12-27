;;; hermes-sessions-tests.el --- sessions tests for hermes-el  -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'hermes-test-helpers)

(defun hermes-sessions-test--render (sessions)
  "Render SESSIONS through the browser's `session.list' result shape."
  (with-current-buffer
      (hermes-buffer--get "*Hermes Sessions*" #'hermes-sessions-mode)
    (hermes-sessions--render `((sessions . ,sessions)))))

(ert-deftest hermes-sessions-pin-projection-tolerates-absent-table ()
  "Absent cached tables do not break projection; present tables still update."
  (with-temp-buffer
    (hermes-sessions-mode)
    (let ((session '((id . "s1") (profile . "work"))))
      (setq hermes-sessions--session-map nil)
      (hermes-sessions--pin-project session t)
      (should-not hermes-sessions--session-map)
      (setq hermes-sessions--session-map (make-hash-table :test #'equal))
      (hermes-sessions--pin-project session t)
      (should (eq (hermes-sessions--pin-state
                   (gethash '("work" . "s1") hermes-sessions--session-map))
                  'pinned)))))

(ert-deftest hermes-sessions-rows-from-session-list ()
  "Session rows map the `session.list' result fields to columns."
  (let* ((rows (hermes-sessions--rows
                '(((id . "s1") (title . "First") (message_count . 3)
                   (source . "tui") (profile . "work")))))
         (entry (cadr (car rows))))
    (should (equal (caar rows) '("work" . "s1")))
    (should (equal (aref entry 0) "s1"))
    (should (equal (aref entry 1) "First"))
    (should (equal (aref entry 2) "3"))
    (should (equal (aref entry 3) "tui"))
    (should (equal (aref entry 4) "work"))))

(ert-deftest hermes-sessions-rows-format-canonical-title-with-date ()
  "Canonical Emacs titles retain useful date and time context in session rows."
  (let* ((rows (hermes-sessions--rows
                '(((id . "s1")
                   (title . "emacs-hermes--20260807T183045.123456Z--emacs")))))
         (entry (cadr (car rows))))
    (should (equal (aref entry 1) "emacs-hermes · 2026-08-07 18:30"))))

(ert-deftest hermes-session-title-policy-is-strict-and-bounded ()
  "Canonical titles parse strictly, preserve identity, and fit backend limits."
  (let* ((time (encode-time 45 30 18 7 8 2026 t))
         (title (hermes-session-title-canonicalize "emacs-hermes" nil time))
         (renamed (hermes-session-title-canonicalize "frontend" title time))
         (long (hermes-session-title-canonicalize (make-string 120 ?x) nil time)))
    (should (equal title "emacs-hermes--20260807T183045.000000Z--emacs"))
    (should (equal renamed "frontend--20260807T183045.000000Z--emacs"))
    (should (= (length long) 100))
    (should (equal (hermes-session-title-chat-display title) "emacs-hermes"))
    (should (equal (hermes-session-title-chat-display
                    "emacs-hermes--20260807T183045.000000Z--other")
                   "emacs-hermes--20260807T183045.000000Z--other"))))

(ert-deftest hermes-session-title-derived-label-trims-opening-message ()
  "Derived labels take the first line, collapse whitespace and cut at a word."
  (should (equal (hermes-session-title-derived-label
                  "\n  Fix the   title \nsecond line")
                 "Fix the title"))
  (let ((label (hermes-session-title-derived-label
                (concat (make-string 30 ?a) " " (make-string 40 ?b)))))
    (should (equal label (concat (make-string 30 ?a) "…")))
    (should (string-suffix-p "…" label)))
  (let ((label (hermes-session-title-derived-label (make-string 60 ?x))))
    (should (= (length label) (1+ hermes-session-title-derived-limit)))
    (should (string-prefix-p
             (make-string hermes-session-title-derived-limit ?x)
             label)))
  (should-not (hermes-session-title-derived-label "  \n ")))

(ert-deftest hermes-sessions-store-chat-title-patches-rest ()
  "The clear-time title store PATCHes the REST session route."
  (let (calls)
    (cl-letf (((symbol-function 'hermes-sessions--rest)
               (lambda (client method path &optional body query)
                 (setq calls (list client method path body query))
                 (hermes--promise-resolved '((ok . t))))))
      (should (eq hermes-chat--store-session-title-function
                  #'hermes-sessions--store-chat-title))
      (hermes-sessions--store-chat-title 'client "sid/1" "Label--TS--emacs"))
    (should (equal calls
                   (list 'client "PATCH" "/api/sessions/sid%2F1"
                         '((title . "Label--TS--emacs")) nil)))))

(ert-deftest hermes-sessions-rows-face-every-column ()
  "Session rows give every column its own face."
  (let* ((row (car (hermes-sessions--rows
                    '(((id . "s1") (title . "First")
                       (message_count . 3) (source . "tui")
                       (profile . "work"))))))
         (entry (cadr row)))
    (should (eq (get-text-property 0 'face (aref entry 0))
                'hermes-browser-identifier))
    (should (eq (get-text-property 0 'face (aref entry 1))
                'hermes-browser-title))
    (should (eq (get-text-property 0 'face (aref entry 2))
                'hermes-browser-message-count))
    (should (eq (get-text-property 0 'face (aref entry 3))
                'hermes-browser-source))
    (should (eq (get-text-property 0 'face (aref entry 4))
                'hermes-browser-profile))))

(ert-deftest hermes-sessions-mode-keymap-keeps-ret-and-adds-actions ()
  "The browser keeps RET resume and exposes native history/actions."
  (should (eq (keymap-lookup hermes-sessions-mode-map "RET")
              #'hermes-sessions-open))
  (should (eq (keymap-lookup hermes-sessions-mode-map "v")
              #'hermes-sessions-view))
  (should (eq (keymap-lookup hermes-sessions-mode-map "r")
              #'hermes-sessions-rename))
  (should (eq (keymap-lookup hermes-sessions-mode-map "d")
              #'hermes-sessions-delete))
  (should (eq (keymap-lookup hermes-sessions-mode-map "a")
              #'hermes-sessions-archive))
  (should (eq (keymap-lookup hermes-sessions-mode-map "s")
              #'hermes-sessions-search))
  (should (eq (keymap-lookup hermes-sessions-mode-map "w")
              #'hermes-sessions-export)))

(ert-deftest hermes-sessions-fetches-search-and-all-profile-rest-routes ()
  "Search and aggregate modes use their documented dashboard REST routes."
  (let (calls)
    (cl-letf (((symbol-function 'hermes-sessions--rest)
               (lambda (_client method path &optional _body query)
                 (push (list method path query) calls)
                 (hermes--promise-resolved '((sessions . nil))))))
      (with-temp-buffer
        (setq hermes-sessions--search-query "needle"
              hermes-sessions--search-profile "work")
        (hermes-sessions--fetch 'client)
        (setq hermes-sessions--search-query nil
              hermes-sessions--all-profiles t)
        (hermes-sessions--fetch 'client)))
    (should (member '("GET" "/api/sessions/search"
                      ((q . "needle") (limit . 100) (profile . "work"))) calls))
    (should (member '("GET" "/api/profiles/sessions"
                      ((profile . "all") (limit . 100)
                       (archived . "exclude")))
                    calls))))

(ert-deftest hermes-sessions-search-rejects-with-message ()
  "Search failure reports the dashboard error without replacing current rows."
  (let (shown)
    (cl-letf (((symbol-function 'hermes-browser--existing-client) (lambda () nil))
              ((symbol-function 'hermes-dashboard-transport-acquire)
               (lambda (&rest _) 'fake-client))
              ((symbol-function 'hermes-dashboard-transport-release) #'ignore)
              ((symbol-function 'hermes-sessions--rest)
               (lambda (&rest _) (hermes--promise-rejected "search failed")))
              ((symbol-function 'message)
               (lambda (fmt &rest args) (setq shown (apply #'format fmt args)))))
      (unwind-protect
          (progn
            (hermes-sessions-test--render '(((id . "s1"))))
            (with-current-buffer "*Hermes Sessions*"
              (hermes-sessions-search "needle" "work")
              (should (assoc '("" . "s1") tabulated-list-entries)))
            (should (equal shown "Hermes: search failed")))
        (when (get-buffer "*Hermes Sessions*")
          (kill-buffer "*Hermes Sessions*"))))))

(ert-deftest hermes-sessions-search-results-render-and-cache ()
  "The REST search `results' envelope feeds rows and selected-session cache."
  (let ((result '((results . (((session_id . "search-1")
                               (snippet . "Hit")))))))
    (with-temp-buffer
      (setq hermes-sessions--search-profile "work")
      (should (equal (caar (hermes-sessions--result-rows result))
                     '("work" . "search-1")))
      (hermes-sessions--record-result result)
      (should (equal (hermes-transport--get
                      (gethash '("work" . "search-1")
                               hermes-sessions--session-map)
                      'title)
                     "Hit")))))

(ert-deftest hermes-sessions-duplicate-ids-keep-profile-identity ()
  "Rows with one durable id remain distinct across profiles."
  (let ((rows (hermes-sessions--rows
               '(((id . "same") (profile . "one"))
                 ((id . "same") (profile . "two"))))))
    (should (equal (mapcar #'car rows)
                   '(("one" . "same") ("two" . "same"))))))

(ert-deftest hermes-sessions-archive-patches-selected-profile-session ()
  "Archive sends the selected session id, profile, and archived flag."
  (let (request)
    (cl-letf (((symbol-function 'hermes-browser--run-on-client)
               (lambda (make-promise &optional _on-success)
                 (funcall make-promise 'client)))
              ((symbol-function 'hermes-sessions--rest)
               (lambda (_client method path &optional body _query)
                 (setq request (list method path body))
                 (hermes--promise-resolved '((ok . t))))))
      (hermes-sessions-test--render
       '(((id . "s1") (title . "First") (profile . "work"))))
      (unwind-protect
          (with-current-buffer "*Hermes Sessions*"
            (goto-char (point-min))
            (search-forward "s1")
            (beginning-of-line)
            (hermes-sessions-archive))
        (kill-buffer "*Hermes Sessions*")))
    (should (equal request
                   '("PATCH" "/api/sessions/s1"
                     ((archived . t) (profile . "work")))))))

(ert-deftest hermes-sessions-unarchive-sends-json-false ()
  "Unarchive sends the encoder's exact JSON false sentinel."
  (let (body)
    (cl-letf (((symbol-function 'hermes-browser--run-on-client)
               (lambda (make-promise &optional _on-success)
                 (funcall make-promise 'client)))
              ((symbol-function 'hermes-sessions--rest)
               (lambda (_client _method _path &optional sent _query)
                 (setq body sent)
                 (hermes--promise-resolved '((ok . t))))))
      (hermes-sessions-test--render
       '(((id . "s1") (profile . "work") (archived . t))))
      (unwind-protect
          (with-current-buffer "*Hermes Sessions*"
            (goto-char (point-min))
            (search-forward "s1")
            (beginning-of-line)
            (hermes-sessions-unarchive))
        (kill-buffer "*Hermes Sessions*")))
    (should (eq (alist-get 'archived body) :false))))

(ert-deftest hermes-sessions-archive-rejects-with-message ()
  "Archive failure reports the dashboard error and keeps the selected row."
  (let (shown)
    (cl-letf (((symbol-function 'hermes-browser--existing-client) (lambda () nil))
              ((symbol-function 'hermes-dashboard-transport-acquire)
               (lambda (&rest _) 'fake-client))
              ((symbol-function 'hermes-dashboard-transport-release) #'ignore)
              ((symbol-function 'hermes-sessions--rest)
               (lambda (&rest _) (hermes--promise-rejected "archive failed")))
              ((symbol-function 'message)
               (lambda (fmt &rest args) (setq shown (apply #'format fmt args)))))
      (unwind-protect
          (progn
            (hermes-sessions-test--render
             '(((id . "s1") (profile . "work"))))
            (with-current-buffer "*Hermes Sessions*"
              (goto-char (point-min))
              (search-forward "s1")
              (beginning-of-line)
              (hermes-sessions-archive)
              (should (assoc '("work" . "s1") tabulated-list-entries)))
            (should (equal shown "Hermes: archive failed")))
        (when (get-buffer "*Hermes Sessions*")
          (kill-buffer "*Hermes Sessions*"))))))

(ert-deftest hermes-sessions-archive-stale-success-does-not-report-or-refresh ()
  "A late archive cannot report success or refresh a superseded list."
  (let ((patch (hermes--promise-make)) messages refreshed)
    (cl-letf (((symbol-function 'hermes-browser--run-on-client)
               (lambda (make-promise &optional on-success)
                 (hermes--promise-then (funcall make-promise 'client) on-success)))
              ((symbol-function 'hermes-sessions--rest)
               (lambda (_client method &rest _)
                 (if (equal method "PATCH")
                     patch
                   (error "A stale archive must not start a new API read"))))
              ((symbol-function 'hermes-sessions--revert)
               (lambda (&rest _) (setq refreshed t)))
              ((symbol-function 'message)
               (lambda (format-string &rest args)
                 (push (apply #'format format-string args) messages))))
      (unwind-protect
          (progn
            (hermes-sessions-test--render
             '(((id . "s1") (profile . "work"))))
            (with-current-buffer "*Hermes Sessions*"
              (goto-char (point-min))
              (search-forward "s1")
              (beginning-of-line)
              (hermes-sessions-archive)
              (hermes-browser--next-request-generation)
              (hermes--promise-resolve patch '((ok . t)))
              (should-not refreshed)
              (should-not (cl-find-if (lambda (text)
                                        (string-match-p "archived" text))
                                      messages))))
        (when (get-buffer "*Hermes Sessions*")
          (kill-buffer "*Hermes Sessions*"))))))

(ert-deftest hermes-sessions-open-preserves-profile ()
  "Opening a row resumes its durable id under its owning profile."
  (let ((instance '("remote" . "https://hermes.example.test")) resumed)
    (cl-letf (((symbol-function 'hermes-instance-resolve)
               (lambda () instance))
              ((symbol-function 'hermes-chat-resume-session)
               (lambda (&rest args) (setq resumed args))))
      (hermes-sessions-test--render
       '(((id . "same") (title . "Other") (profile . "work"))))
      (unwind-protect
          (with-current-buffer "*Hermes Sessions*"
            (goto-char (point-min))
            (search-forward "same")
            (beginning-of-line)
            (hermes-sessions-open))
        (kill-buffer "*Hermes Sessions*")))
    (should (equal resumed (list "same" "Other" "work" instance)))))

(ert-deftest hermes-sessions-profile-history-and-rename-use-rest ()
  "Profile-owned view and rename requests target the owning REST database."
  (let (requests)
    (cl-letf (((symbol-function 'hermes-dashboard-transport-api-request-async)
               (lambda (method path &rest args)
                 (let ((body (plist-get args :body)) (query (plist-get args :query)))
                 (push (list method path body query) requests)
                 (if (string-suffix-p "/mutation-snapshot" path)
                     (hermes--promise-rejected
                      (concat "Hermes dashboard request failed (HTTP 404): "
                              "No such API endpoint: " path))
                   (hermes--promise-resolved (hermes-sessions-test--page 0 0)))))))
      (hermes-sessions--history-promise 'client "s1" "s1" "work")
      (hermes-sessions--set-title-promise 'client "s1" "Renamed" "work"))
    (should (member '("GET" "/api/sessions/s1/messages" nil
                      ((profile . "work") (limit . 500) (offset . 0) (order . "oldest")))
                    requests))
    (should (member '("PATCH" "/api/sessions/s1"
                      ((title . "Renamed") (profile . "work")) nil)
                    requests))))

(ert-deftest hermes-sessions-set-title-falls-back-to-rest-on-unknown-method ()
  "A -32601 refusal of `session.title' renames through REST instead."
  (let ((requests nil) (outcome 'none))
    (cl-letf (((symbol-function 'hermes-dashboard-transport-session-title)
               (lambda (_client &rest args)
                 (funcall (plist-get args :reject)
                          (propertize "unknown method: session.title -- not available"
                                      'hermes-rpc-code -32601
                                      'hermes-rpc-method "session.title"))))
              ((symbol-function 'hermes-dashboard-transport-api-request-async)
               (lambda (method path &rest args)
                 (push (list method path (plist-get args :body)) requests)
                 (if (string-suffix-p "/mutation-snapshot" path)
                     (hermes--promise-resolved
                      '((exists . t) (session_id . "s1")
                        (runtime_revision . 3) (runtime_generation . 4)))
                   (hermes--promise-resolved '((title . "Renamed")))))))
      (hermes--promise-then (hermes-sessions--set-title-promise 'client "s1" "Renamed" nil)
                            (lambda (result) (setq outcome result)))
      (should (equal (cdr (assq 'title outcome)) "Renamed"))
      (should (equal (mapcar (lambda (request) (list (car request) (cadr request)))
                             requests)
                     '(("PATCH" "/api/sessions/s1")
                       ("GET" "/api/sessions/s1/mutation-snapshot"))))
      (let ((body (cl-third (car requests))))
        (should (equal (cdr (assq 'title body)) "Renamed"))
        (should (= (cdr (assq 'expected_revision body)) 3))
        (should (= (cdr (assq 'expected_generation body)) 4))
        (should (stringp (cdr (assq 'request_id body))))))))

(ert-deftest hermes-sessions-set-title-keeps-other-refusals ()
  "Any other refusal of `session.title' rejects the promise without REST."
  (let ((requests nil) (failure 'none))
    (cl-letf (((symbol-function 'hermes-dashboard-transport-session-title)
               (lambda (_client &rest args)
                 (funcall (plist-get args :reject)
                          (propertize "session busy" 'hermes-rpc-code 4009
                                      'hermes-rpc-method "session.title"))))
              ((symbol-function 'hermes-dashboard-transport-api-request-async)
               (lambda (&rest _)
                 (push 'rest requests)
                 (hermes--promise-resolved '((ok . t))))))
      (hermes--promise-catch (hermes-sessions--set-title-promise 'client "s1" "Renamed" nil)
                             (lambda (message) (setq failure message)))
      (should (eql (get-text-property 0 'hermes-rpc-code failure) 4009))
      (should-not requests))))

(ert-deftest hermes-sessions-title-reads-session-info-on-unknown-method ()
  "A -32601 refusal of the `session.title' read falls back to `session.info'."
  (let ((info-args nil) (outcome 'none))
    (cl-letf (((symbol-function 'hermes-dashboard-transport-session-title-fetch)
               (lambda (_client &rest args)
                 (funcall (plist-get args :reject)
                          (propertize "unknown method: session.title -- not available"
                                      'hermes-rpc-code -32601
                                      'hermes-rpc-method "session.title"))))
              ((symbol-function 'hermes-dashboard-transport-session-info)
               (lambda (_client &rest args)
                 (setq info-args args)
                 (funcall (plist-get args :resolve)
                          '((title . "Server Title") (source . "cli"))))))
      (hermes--promise-then (hermes-sessions--title-promise 'client "s1")
                            (lambda (result) (setq outcome result)))
      (should (equal (plist-get info-args :session-id) "s1"))
      (should (equal (cdr (assq 'title outcome)) "Server Title")))))

(ert-deftest hermes-sessions-title-keeps-the-session-title-answer ()
  "When `session.title' answers the read, no `session.info' is sent."
  (let ((info-calls 0) (outcome 'none))
    (cl-letf (((symbol-function 'hermes-dashboard-transport-session-title-fetch)
               (lambda (_client &rest args)
                 (funcall (plist-get args :resolve) '((title . "Direct Title")))))
              ((symbol-function 'hermes-dashboard-transport-session-info)
               (lambda (&rest _) (setq info-calls (1+ info-calls)))))
      (hermes--promise-then (hermes-sessions--title-promise 'client "s1")
                            (lambda (result) (setq outcome result)))
      (should (equal (cdr (assq 'title outcome)) "Direct Title"))
      (should (= info-calls 0)))))

(ert-deftest hermes-sessions-registers-its-title-functions-for-the-chat ()
  "The chat facade reaches the REST and session.info fallbacks through the registry."
  (should (eq hermes-chat--set-session-title-function
              #'hermes-sessions--push-chat-title))
  (should (eq hermes-chat--fetch-session-title-function
              #'hermes-sessions--fetch-chat-title)))

(ert-deftest hermes-sessions-delete-preserves-profile-query ()
  "Delete targets the selected row's owning profile."
  (let (query)
    (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
              ((symbol-function 'hermes-browser--existing-client) (lambda () nil))
              ((symbol-function 'hermes-dashboard-transport-acquire)
               (lambda (&rest _) 'fake-client))
              ((symbol-function 'hermes-dashboard-transport-release) #'ignore)
              ((symbol-function 'hermes-sessions--rest)
               (lambda (_client _method _path &optional _body sent-query)
                 (setq query sent-query)
                 (hermes--promise-resolved '((ok . t))))))
      (hermes-sessions-test--render
       '(((id . "s1") (profile . "work"))))
      (unwind-protect
          (with-current-buffer "*Hermes Sessions*"
            (goto-char (point-min))
            (search-forward "s1")
            (beginning-of-line)
            (hermes-sessions-delete))
        (kill-buffer "*Hermes Sessions*")))
    (should (equal query '((profile . "work"))))))

(ert-deftest hermes-sessions-late-rename-does-not-touch-retargeted-buffers ()
  "An instance A rename cannot update instance B list or detail buffers."
  (let ((a '("a" . "http://a")) (b '("b" . "http://b"))
        (identity '("work" . "same")))
    (unwind-protect
        (progn
          (hermes-sessions-test--render
           '(((id . "same") (profile . "work") (title . "B title"))))
          (with-current-buffer "*Hermes Sessions*"
            (hermes-browser--own-instance b))
          (hermes-sessions--render-detail
           '((id . "same") (profile . "work") (title . "B title")) nil 0 nil b)
          (hermes-sessions--after-rename nil a identity "A title")
          (with-current-buffer "*Hermes Sessions*"
            (should (equal (substring-no-properties
                            (aref (cadr (assoc identity tabulated-list-entries)) 1))
                           "B title")))
          (with-current-buffer "*Hermes Session: work/same*"
            (should (equal (hermes-transport--get
                            hermes-sessions--detail-session 'title)
                           "B title"))))
      (dolist (name '("*Hermes Sessions*" "*Hermes Session: work/same*"))
        (when (get-buffer name) (kill-buffer name))))))

(ert-deftest hermes-sessions-late-delete-does-not-touch-retargeted-buffers ()
  "An instance A delete cannot remove instance B list or detail state."
  (let ((a '("a" . "http://a")) (b '("b" . "http://b"))
        (identity '("work" . "same")))
    (unwind-protect
        (progn
          (hermes-sessions-test--render
           '(((id . "same") (profile . "work") (title . "B title"))))
          (with-current-buffer "*Hermes Sessions*"
            (hermes-browser--own-instance b))
          (hermes-sessions--render-detail
           '((id . "same") (profile . "work") (title . "B title")) nil 0 nil b)
          (hermes-sessions--after-delete nil a identity)
          (with-current-buffer "*Hermes Sessions*"
            (should (assoc identity tabulated-list-entries)))
          (should (buffer-live-p (get-buffer "*Hermes Session: work/same*"))))
      (dolist (name '("*Hermes Sessions*" "*Hermes Session: work/same*"))
        (when (get-buffer name) (kill-buffer name))))))

(ert-deftest hermes-sessions-late-rename-does-not-report-success ()
  "An instance A rename cannot report success after retargeting to B."
  (let ((pending (hermes--promise-make)) messages)
    (cl-letf (((symbol-function 'hermes-browser--existing-client) (lambda () 'test-client))
              ((symbol-function 'read-string) (lambda (&rest _) "A title"))
              ((symbol-function 'hermes-sessions--set-title-promise)
               (lambda (&rest _) pending))
              ((symbol-function 'message)
               (lambda (format-string &rest args)
                 (push (apply #'format format-string args) messages))))
      (unwind-protect
          (progn
            (hermes-sessions-test--render
             '(((id . "same") (profile . "work") (title . "Old"))))
            (with-current-buffer "*Hermes Sessions*"
              (hermes-browser--own-instance '("a" . "http://a"))
              (goto-char (point-min))
              (hermes-sessions-rename)
              (hermes-browser--own-instance '("b" . "http://b")))
            (hermes--promise-resolve pending '((ok . t)))
            (should-not messages))
        (when (get-buffer "*Hermes Sessions*")
          (kill-buffer "*Hermes Sessions*"))))))

(ert-deftest hermes-sessions-late-delete-does-not-report-success ()
  "An instance A delete cannot report success after retargeting to B."
  (let ((pending (hermes--promise-make)) messages)
    (cl-letf (((symbol-function 'hermes-browser--existing-client) (lambda () 'test-client))
              ((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
              ((symbol-function 'hermes-sessions--rest)
               (lambda (&rest _) pending))
              ((symbol-function 'message)
               (lambda (format-string &rest args)
                 (push (apply #'format format-string args) messages))))
      (unwind-protect
          (progn
            (hermes-sessions-test--render
             '(((id . "same") (profile . "work") (title . "Old"))))
            (with-current-buffer "*Hermes Sessions*"
              (hermes-browser--own-instance '("a" . "http://a"))
              (goto-char (point-min))
              (hermes-sessions-delete)
              (hermes-browser--own-instance '("b" . "http://b")))
            (hermes--promise-resolve pending '((ok . t)))
            (should-not messages))
        (when (get-buffer "*Hermes Sessions*")
          (kill-buffer "*Hermes Sessions*"))))))

(ert-deftest hermes-sessions-export-writes-detail-markdown ()
  "Export refreshes detail history and writes it as Markdown."
  (let ((file (make-temp-file "hermes-session-" nil ".md")))
    (unwind-protect
        (let ((buffer (hermes-sessions--render-detail
                       '((id . "s1") (title . "First"))
                       '(((role . "user") (text . "hello"))) 1)))
          (unwind-protect
              (with-current-buffer buffer
                (cl-letf (((symbol-function 'hermes-browser--with-client)
                           (lambda (fn) (funcall fn 'fixture #'ignore)))
                          ((symbol-function 'hermes-sessions--history-promise)
                           (lambda (&rest _)
                             (hermes--promise-resolved
                              '((messages . (((role . "user") (text . "hello")))))))))
                  (hermes-sessions-export file))
                (with-temp-buffer
                  (insert-file-contents file)
                  (should (string-match-p "# First" (buffer-string)))
                  (should (string-match-p "## user" (buffer-string)))
                  (should (string-match-p "hello" (buffer-string)))))
            (kill-buffer buffer)))
      (delete-file file))))

(ert-deftest hermes-sessions-export-fallback-keeps-chat-transport-owner ()
  "Export falls back to REST without rebinding its live chat session."
  (let ((chat-owner 'shared-chat-client)
        started stopped resumed request exported)
    (cl-letf (((symbol-function 'hermes-browser--existing-client)
               (lambda () chat-owner))
              ((symbol-function 'hermes-dashboard-transport-start)
               (lambda (&rest _) (setq started t)))
              ((symbol-function 'hermes-dashboard-transport-stop)
               (lambda (&rest _) (setq stopped t)))
              ((symbol-function 'hermes-dashboard-transport-session-history)
               (lambda (_client _session-id &rest args)
                 (funcall (plist-get args :reject) "session not found")))
              ((symbol-function 'hermes-dashboard-transport-session-resume)
               (lambda (&rest _) (setq resumed t)))
              ((symbol-function 'hermes-dashboard-transport-api-request-async)
               (lambda (method path &rest args)
                 (let ((client (plist-get args :client))
                       (body (plist-get args :body)) (query (plist-get args :query)))
                 (should (eq client chat-owner))
                 (setq request (list method path body query))
                 (hermes--promise-resolved (hermes-sessions-test--page 0 0)))))
              ((symbol-function 'hermes-sessions--write-export)
               (lambda (&rest _) (setq exported t))))
      (unwind-protect
          (progn
            (hermes-sessions-test--render '(((id . "stored"))))
            (with-current-buffer "*Hermes Sessions*"
              (goto-char (point-min))
              (search-forward "stored")
              (beginning-of-line)
              (hermes-browser--own-instance (hermes-instance-resolve))
              (hermes-sessions-export "unused.md"))
            (should exported)
            (should (equal request
                           '("GET" "/api/sessions/stored/messages" nil
                             ((limit . 500) (offset . 0) (order . "oldest")))))
            (should (eq chat-owner 'shared-chat-client))
            (should-not resumed)
            (should-not started)
            (should-not stopped))
        (when (get-buffer "*Hermes Sessions*")
          (kill-buffer "*Hermes Sessions*"))))))

(ert-deftest hermes-sessions-detail-renders-history-messages ()
  "The detail buffer renders user, assistant, and tool history readably."
  (let ((buffer (hermes-sessions--render-detail
                 '((id . "s1") (title . "First") (source . "tui"))
                 '(((role . "user") (text . "hi there"))
                   ((role . "assistant") (text . "hello back"))
                   ((role . "tool") (name . "terminal")
                    (context . "make test")))
                 3)))
    (unwind-protect
        (with-current-buffer buffer
          (should (derived-mode-p 'hermes-session-detail-mode))
          (let ((text (buffer-substring-no-properties (point-min) (point-max))))
            (should (string-match-p "Session: First" text))
            (should (string-match-p "ID: s1" text))
            (should (string-match-p "Messages: 3" text))
            (should (string-match-p "\\[user\\]" text))
            (should (string-match-p "hi there" text))
            (should (string-match-p "\\[assistant\\]" text))
            (should (string-match-p "hello back" text))
            (should (string-match-p "\\[tool: terminal\\]" text))
            (should (string-match-p "make test" text))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest hermes-sessions-detail-uses-display-projection ()
  "Session detail and export show display fields and skip hidden rows."
  (let ((buffer (hermes-sessions--render-detail
                 '((id . "s1") (title . "First")) hermes-test-display-history 5)))
    (unwind-protect
        (with-current-buffer buffer
          (hermes-test-assert-display-history (buffer-string))
          (should-not (string-match-p "Reasoning" (buffer-string))))
      (kill-buffer buffer)))
  (hermes-test-assert-display-history
   (hermes-sessions--markdown '((id . "s1")) hermes-test-display-history)))

(ert-deftest hermes-sessions-display-string-renders-structured-fallbacks ()
  "Structured history values render type or object fallback text."
  (should (equal (hermes-sessions--display-string '((type . "image_url")))
                 "[image_url]"))
  (should (string-match-p "foo"
                          (hermes-sessions--display-string
                           '((foo . "bar"))))))

(ert-deftest hermes-sessions-detail-renders-tool-name-fallbacks ()
  "Tool messages and tool calls use alternate name fields."
  (let ((buffer (hermes-sessions--render-detail
                 '((id . "s1") (title . "First"))
                 '(((role . "tool") (tool_name . "terminal")
                    (output . "done"))
                   ((role . "assistant") (text . "running")
                    (tool_calls . [((id . "call-1")
                                    (name . "terminal")
                                    (arguments . "make test"))])))
                 2)))
    (unwind-protect
        (with-current-buffer buffer
          (let ((text (buffer-substring-no-properties (point-min) (point-max))))
            (should (string-match-p "\\[tool: terminal\\]" text))
            (should (string-match-p "tool-call: terminal" text))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest hermes-sessions-view-fetches-history-and-renders-detail ()
  "Viewing a row requests `session.history' and renders the result."
  (let ((history-result '((count . 2)
                          (messages . (((role . "user") (text . "question"))
                                       ((role . "assistant")
                                        (text . "answer"))))))
        (instance '("remote" . "https://hermes.example.test"))
        (hermes-instances
         '(("remote" . "https://hermes.example.test")))
        history-session stopped)
    (cl-letf (((symbol-function 'hermes-browser--existing-client) (lambda () nil))
              ((symbol-function 'hermes-dashboard-transport-acquire)
               (lambda (&rest _) 'fake-client))
              ((symbol-function 'hermes-dashboard-transport-release)
               (lambda (client &rest _) (setq stopped client)))
              ((symbol-function 'hermes-dashboard-transport-session-history)
               (lambda (client session-id &rest args)
                 (should (eq client 'fake-client))
                 (setq history-session session-id)
                 (funcall (plist-get args :resolve) history-result))))
      (unwind-protect
          (progn
            (hermes-sessions-test--render
             '(((id . "s1") (title . "First") (message_count . 2))))
            (with-current-buffer "*Hermes Sessions*"
              (setq hermes-instance instance)
              (goto-char (point-min))
              (search-forward "s1")
              (beginning-of-line)
              (hermes-sessions-view))
            (should (equal history-session "s1"))
            (should (eq stopped 'fake-client))
            (with-current-buffer "*Hermes Session: s1*"
              (should (equal hermes-instance instance))
              (should (string-match-p "question" (buffer-string)))
              (should (string-match-p "answer" (buffer-string)))))
        (dolist (name '("*Hermes Sessions*" "*Hermes Session: s1*"))
          (when (get-buffer name)
            (kill-buffer name)))))))

(ert-deftest hermes-sessions-view-stale-detail-live-id-reads-durable-rest ()
  "Detail refresh reads durable history after stale live history fails."
  (let ((history-result '((count . 1)
                          (messages . (((role . "assistant")
                                        (text . "stored"))))))
        history-session rest-request resume-called stopped)
    (cl-letf (((symbol-function 'hermes-browser--existing-client) (lambda () nil))
              ((symbol-function 'hermes-dashboard-transport-acquire)
               (lambda (&rest _) 'fake-client))
              ((symbol-function 'hermes-dashboard-transport-release)
               (lambda (client &rest _) (setq stopped client)))
              ((symbol-function 'hermes-dashboard-transport-session-history)
               (lambda (client session-id &rest args)
                 (should (eq client 'fake-client))
                 (setq history-session session-id)
                 (funcall (plist-get args :reject) "session not found")))
              ((symbol-function 'hermes-dashboard-transport-session-resume)
               (lambda (&rest _) (setq resume-called t)))
              ((symbol-function 'hermes-dashboard-transport-api-request-async)
               (lambda (method path &rest args)
                 (let ((client (plist-get args :client))
                       (body (plist-get args :body)) (query (plist-get args :query)))
                 (should (eq client 'fake-client))
                 (setq rest-request (list method path body query))
                 (hermes--promise-resolved
                  (append history-result
                          '((pagination . ((limit . 500) (offset . 0)
                                           (order . "oldest") (returned . 1))))))))))
      (unwind-protect
          (progn
            (hermes-sessions--render-detail
             '((id . "durable-1") (live_session_id . "dead-live")
               (title . "Stored"))
             nil 0)
            (with-current-buffer "*Hermes Session: durable-1*"
              (hermes-browser--own-instance (hermes-instance-resolve))
              (hermes-sessions-view))
            (should (equal history-session "dead-live"))
            (should (equal rest-request
                           '("GET" "/api/sessions/durable-1/messages" nil
                             ((limit . 500) (offset . 0) (order . "oldest")))))
            (should-not resume-called)
            (should (eq stopped 'fake-client))
            (with-current-buffer "*Hermes Session: durable-1*"
              (should (string-match-p "stored" (buffer-string)))))
        (when (get-buffer "*Hermes Session: durable-1*")
          (kill-buffer "*Hermes Session: durable-1*"))))))

(ert-deftest hermes-sessions-view-fallback-keeps-chat-transport-owner ()
  "History fallback reads REST without rebinding its live chat session."
  (let ((chat-owner 'shared-chat-client)
        started stopped resumed request)
    (cl-letf (((symbol-function 'hermes-browser--existing-client)
               (lambda () chat-owner))
              ((symbol-function 'hermes-dashboard-transport-start)
               (lambda (&rest _) (setq started t)))
              ((symbol-function 'hermes-dashboard-transport-stop)
               (lambda (&rest _) (setq stopped t)))
              ((symbol-function 'hermes-dashboard-transport-session-history)
               (lambda (_client _session-id &rest args)
                 (funcall (plist-get args :reject) "session not found")))
              ((symbol-function 'hermes-dashboard-transport-session-resume)
               (lambda (&rest _) (setq resumed t)))
              ((symbol-function 'hermes-dashboard-transport-api-request-async)
               (lambda (method path &rest args)
                 (let ((client (plist-get args :client))
                       (body (plist-get args :body)) (query (plist-get args :query)))
                 (should (eq client chat-owner))
                 (setq request (list method path body query))
                 (hermes--promise-resolved (hermes-sessions-test--page 0 0))))))
      (unwind-protect
          (progn
            (hermes-sessions-test--render '(((id . "stored"))))
            (with-current-buffer "*Hermes Sessions*"
              (goto-char (point-min))
              (search-forward "stored")
              (beginning-of-line)
              (hermes-browser--own-instance (hermes-instance-resolve))
              (hermes-sessions-view))
            (should (equal request
                           '("GET" "/api/sessions/stored/messages" nil
                             ((limit . 500) (offset . 0) (order . "oldest")))))
            (should (eq chat-owner 'shared-chat-client))
            (should-not resumed)
            (should-not started)
            (should-not stopped))
        (dolist (name '("*Hermes Sessions*" "*Hermes Session: stored*"))
          (when (get-buffer name) (kill-buffer name)))))))

(ert-deftest hermes-sessions-rename-fallback-keeps-chat-transport-owner ()
  "Rename fallback patches REST without rebinding its live chat session."
  (let ((chat-owner 'shared-chat-client)
        started stopped resumed request)
    (cl-letf (((symbol-function 'hermes-browser--existing-client)
               (lambda () chat-owner))
              ((symbol-function 'hermes-dashboard-transport-start)
               (lambda (&rest _) (setq started t)))
              ((symbol-function 'hermes-dashboard-transport-stop)
               (lambda (&rest _) (setq stopped t)))
              ((symbol-function 'read-string) (lambda (&rest _) "Renamed"))
              ((symbol-function 'hermes-dashboard-transport-session-title)
               (lambda (_client &rest args)
                 (funcall (plist-get args :reject) "session not found")))
              ((symbol-function 'hermes-dashboard-transport-session-resume)
               (lambda (&rest _) (setq resumed t)))
              ((symbol-function 'hermes-sessions--rest)
               (lambda (client method path &optional body query)
                 (should (eq client chat-owner))
                 (setq request (list method path body query))
                 (hermes--promise-resolved '((title . "Renamed"))))))
      (unwind-protect
          (progn
            (hermes-sessions-test--render
             '(((id . "stored") (title . "Old"))))
            (with-current-buffer "*Hermes Sessions*"
              (goto-char (point-min))
              (search-forward "stored")
              (beginning-of-line)
              (hermes-sessions-rename))
            (should (equal request
                           '("PATCH" "/api/sessions/stored"
                             ((title . "Renamed")) nil)))
            (should (eq chat-owner 'shared-chat-client))
            (should-not resumed)
            (should-not started)
            (should-not stopped))
        (when (get-buffer "*Hermes Sessions*")
          (kill-buffer "*Hermes Sessions*"))))))

(ert-deftest hermes-sessions-view-rejects-with-message ()
  "A failed history request reports the gateway error without rendering detail."
  (let (shown)
    (cl-letf (((symbol-function 'hermes-browser--existing-client) (lambda () nil))
              ((symbol-function 'hermes-dashboard-transport-acquire)
               (lambda (&rest _) 'fake-client))
              ((symbol-function 'hermes-dashboard-transport-release) #'ignore)
              ((symbol-function 'hermes-dashboard-transport-session-history)
               (lambda (_client _session-id &rest args)
                 (funcall (plist-get args :reject) "history failed")))
              ((symbol-function 'message)
               (lambda (fmt &rest args)
                 (setq shown (apply #'format fmt args)))))
      (unwind-protect
          (progn
            (hermes-sessions-test--render
             '(((id . "s1") (title . "First") (message_count . 2))))
            (with-current-buffer "*Hermes Sessions*"
              (goto-char (point-min))
              (search-forward "s1")
              (beginning-of-line)
              (hermes-sessions-view))
            (should (equal shown "Hermes: history failed"))
            (should-not (get-buffer "*Hermes Session: s1*")))
        (when (get-buffer "*Hermes Sessions*")
          (kill-buffer "*Hermes Sessions*"))))))

(ert-deftest hermes-sessions-detail-refresh-does-not-resurrect-killed-buffer ()
  "A late detail refresh does not recreate its killed session buffer."
  (let ((promise (hermes--promise-make))
        (buffer (hermes-sessions--render-detail '((id . "s1")) nil 0)))
    (cl-letf (((symbol-function 'hermes-browser--run-on-client)
               (lambda (make-promise &optional on-success)
                 (hermes--promise-then (funcall make-promise 'fake-client)
                                       on-success)))
              ((symbol-function 'hermes-sessions--history-promise)
               (lambda (&rest _) promise)))
      (with-current-buffer buffer (hermes-sessions-view))
      (kill-buffer buffer)
      (hermes--promise-resolve promise '((messages . nil) (count . 0)))
      (should-not (get-buffer "*Hermes Session: s1*")))))

(ert-deftest hermes-sessions-detail-refresh-keeps-newest-result ()
  "An older detail refresh cannot replace a newer history result."
  (let ((first (hermes--promise-make))
        (second (hermes--promise-make))
        (requests 0)
        (buffer (hermes-sessions--render-detail '((id . "s1")) nil 0)))
    (cl-letf (((symbol-function 'hermes-browser--run-on-client)
               (lambda (make-promise &optional on-success)
                 (hermes--promise-then (funcall make-promise 'fake-client)
                                       on-success)))
              ((symbol-function 'hermes-sessions--history-promise)
               (lambda (&rest _)
                 (setq requests (1+ requests))
                 (if (= requests 1) first second))))
      (unwind-protect
          (progn
            (with-current-buffer buffer
              (hermes-sessions-view)
              (hermes-sessions-view))
            (hermes--promise-resolve
             second '((messages . (((role . "assistant") (text . "new"))))
                      (count . 1)))
            (hermes--promise-resolve
             first '((messages . (((role . "assistant") (text . "old"))))
                     (count . 1)))
            (with-current-buffer buffer
              (should (string-match-p "new" (buffer-string)))
              (should-not (string-match-p "old" (buffer-string)))))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest hermes-sessions-replaced-title-keeps-title-face ()
  "An in-place session rename preserves the title column face."
  (unwind-protect
      (progn
        (hermes-sessions-test--render '(((id . "s1") (title . "First"))))
        (with-current-buffer "*Hermes Sessions*"
          (hermes-sessions--replace-browser-row-title '("" . "s1") "Renamed")
          (let ((title (aref (cadr (assoc '("" . "s1")
                                          tabulated-list-entries)) 1)))
            (should (equal title "Renamed"))
            (should (eq (get-text-property 0 'face title)
                        'hermes-browser-title)))))
    (when (get-buffer "*Hermes Sessions*")
      (kill-buffer "*Hermes Sessions*"))))

(ert-deftest hermes-sessions-rename-prompts-and-dispatches-title ()
  "Renaming a selected row prompts and dispatches `session.title'."
  (let (sent stopped)
    (cl-letf (((symbol-function 'hermes-browser--existing-client) (lambda () nil))
              ((symbol-function 'hermes-dashboard-transport-acquire)
               (lambda (&rest _) 'fake-client))
              ((symbol-function 'hermes-dashboard-transport-release)
               (lambda (client &rest _) (setq stopped client)))
              ((symbol-function 'read-string)
               (lambda (&rest _) "Renamed"))
              ((symbol-function 'hermes-dashboard-transport-session-title)
               (lambda (client &rest args)
                 (setq sent (cons client args))
                 (funcall (plist-get args :resolve)
                          '((pending . :json-false) (title . "Renamed"))))))
      (unwind-protect
          (progn
            (hermes-sessions-test--render
             '(((id . "s1") (title . "First") (message_count . 2))))
            (with-current-buffer "*Hermes Sessions*"
              (goto-char (point-min))
              (search-forward "s1")
              (beginning-of-line)
              (hermes-sessions-rename))
            (should (eq (car sent) 'fake-client))
            (should (equal (plist-get (cdr sent) :session-id) "s1"))
            (should (equal (plist-get (cdr sent) :title) "Renamed"))
            (should (eq stopped 'fake-client)))
        (when (get-buffer "*Hermes Sessions*")
          (kill-buffer "*Hermes Sessions*"))))))

(ert-deftest hermes-sessions-rename-from-detail-updates-open-browser ()
  "Renaming from detail keeps an open browser row in sync."
  (cl-letf (((symbol-function 'hermes-browser--existing-client) (lambda () nil))
            ((symbol-function 'hermes-dashboard-transport-acquire)
             (lambda (&rest _) 'fake-client))
            ((symbol-function 'hermes-dashboard-transport-release) #'ignore)
            ((symbol-function 'read-string)
             (lambda (&rest _) "Renamed"))
            ((symbol-function 'hermes-dashboard-transport-session-title)
             (lambda (_client &rest args)
               (funcall (plist-get args :resolve)
                        '((pending . :json-false) (title . "Renamed"))))))
    (unwind-protect
        (progn
          (hermes-sessions-test--render
           '(((id . "s1") (title . "First") (message_count . 2))))
          (hermes-sessions--render-detail
           '((id . "s1") (title . "First") (message_count . 2))
           '(((role . "user") (text . "question")))
           1)
          (dolist (name '("*Hermes Sessions*" "*Hermes Session: s1*"))
            (with-current-buffer name
              (hermes-browser--own-instance (hermes-instance-resolve))))
          (with-current-buffer "*Hermes Session: s1*"
            (hermes-sessions-rename))
          (with-current-buffer "*Hermes Sessions*"
            (should (equal (aref (cadr (assoc '("" . "s1")
                                             tabulated-list-entries)) 1)
                           "Renamed")))
          (with-current-buffer "*Hermes Session: s1*"
            (should (string-match-p "Session: Renamed" (buffer-string)))))
      (dolist (name '("*Hermes Sessions*" "*Hermes Session: s1*"))
        (when (get-buffer name)
          (kill-buffer name))))))

(ert-deftest hermes-sessions-rename-rejects-empty-title-before-dispatch ()
  "Empty rename input is rejected locally before an RPC is sent."
  (let (sent)
    (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "  "))
              ((symbol-function 'hermes-dashboard-transport-session-title)
               (lambda (&rest _) (setq sent t))))
      (unwind-protect
          (progn
            (hermes-sessions-test--render
             '(((id . "s1") (title . "First") (message_count . 2))))
            (with-current-buffer "*Hermes Sessions*"
              (goto-char (point-min))
              (search-forward "s1")
              (beginning-of-line)
              (should-error (hermes-sessions-rename) :type 'user-error))
            (should-not sent))
        (when (get-buffer "*Hermes Sessions*")
          (kill-buffer "*Hermes Sessions*"))))))

(ert-deftest hermes-sessions-rename-rejects-with-message ()
  "A failed rename request reports the gateway error without updating the row."
  (let (shown)
    (cl-letf (((symbol-function 'hermes-browser--existing-client) (lambda () nil))
              ((symbol-function 'hermes-dashboard-transport-acquire)
               (lambda (&rest _) 'fake-client))
              ((symbol-function 'hermes-dashboard-transport-release) #'ignore)
              ((symbol-function 'read-string) (lambda (&rest _) "Renamed"))
              ((symbol-function 'hermes-dashboard-transport-session-title)
               (lambda (_client &rest args)
                 (funcall (plist-get args :reject) "rename failed")))
              ((symbol-function 'message)
               (lambda (fmt &rest args)
                 (setq shown (apply #'format fmt args)))))
      (unwind-protect
          (progn
            (hermes-sessions-test--render
             '(((id . "s1") (title . "First") (message_count . 2))))
            (with-current-buffer "*Hermes Sessions*"
              (goto-char (point-min))
              (search-forward "s1")
              (beginning-of-line)
              (hermes-sessions-rename)
              (should (equal (aref (cadr (assoc '("" . "s1")
                                               tabulated-list-entries)) 1)
                             "First")))
            (should (equal shown "Hermes: rename failed")))
        (when (get-buffer "*Hermes Sessions*")
          (kill-buffer "*Hermes Sessions*"))))))

(ert-deftest hermes-sessions-delete-prompts-and-dispatches-delete ()
  "Deleting a selected row asks for confirmation before `session.delete'."
  (let (deleted stopped)
    (cl-letf (((symbol-function 'hermes-browser--existing-client) (lambda () nil))
              ((symbol-function 'hermes-dashboard-transport-acquire)
               (lambda (&rest _) 'fake-client))
              ((symbol-function 'hermes-dashboard-transport-release)
               (lambda (client &rest _) (setq stopped client)))
              ((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
              ((symbol-function 'hermes-sessions--rest)
               (lambda (client method path &optional _body query)
                 (setq deleted (list client method path query))
                 (hermes--promise-resolved '((ok . t))))))
      (unwind-protect
          (progn
            (hermes-sessions-test--render
             '(((id . "s1") (title . "First") (message_count . 2))))
            (hermes-sessions--render-detail
             '((id . "s1") (title . "First") (message_count . 2))
             '(((role . "user") (text . "question")))
             1)
            (dolist (name '("*Hermes Sessions*" "*Hermes Session: s1*"))
              (with-current-buffer name
                (hermes-browser--own-instance (hermes-instance-resolve))))
            (with-current-buffer "*Hermes Sessions*"
              (goto-char (point-min))
              (search-forward "s1")
              (beginning-of-line)
              (hermes-sessions-delete)
              (should-not (assoc '("" . "s1") tabulated-list-entries)))
            (should-not (get-buffer "*Hermes Session: s1*"))
            (should (equal deleted
                           '(fake-client "DELETE" "/api/sessions/s1" nil)))
            (should (eq stopped 'fake-client)))
        (dolist (name '("*Hermes Sessions*" "*Hermes Session: s1*"))
          (when (get-buffer name)
            (kill-buffer name)))))))

(ert-deftest hermes-sessions-delete-cancel-does-not-dispatch ()
  "Answering no to the delete prompt leaves the session untouched."
  (let (deleted)
    (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) nil))
              ((symbol-function 'hermes-dashboard-transport-session-delete)
               (lambda (&rest _) (setq deleted t))))
      (unwind-protect
          (progn
            (hermes-sessions-test--render
             '(((id . "s1") (title . "First") (message_count . 2))))
            (with-current-buffer "*Hermes Sessions*"
              (goto-char (point-min))
              (search-forward "s1")
              (beginning-of-line)
              (hermes-sessions-delete))
            (should-not deleted))
        (when (get-buffer "*Hermes Sessions*")
          (kill-buffer "*Hermes Sessions*"))))))

(ert-deftest hermes-sessions-delete-rejects-with-message ()
  "A failed delete request reports the gateway error."
  (let (shown)
    (cl-letf (((symbol-function 'hermes-browser--existing-client) (lambda () nil))
              ((symbol-function 'hermes-dashboard-transport-acquire)
               (lambda (&rest _) 'fake-client))
              ((symbol-function 'hermes-dashboard-transport-release) #'ignore)
              ((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
              ((symbol-function 'hermes-sessions--rest)
               (lambda (&rest _)
                 (hermes--promise-rejected "delete failed")))
              ((symbol-function 'message)
               (lambda (fmt &rest args)
                 (setq shown (apply #'format fmt args)))))
      (unwind-protect
          (progn
            (hermes-sessions-test--render
             '(((id . "s1") (title . "First") (message_count . 2))))
            (with-current-buffer "*Hermes Sessions*"
              (goto-char (point-min))
              (search-forward "s1")
              (beginning-of-line)
              (hermes-sessions-delete))
            (should (equal shown "Hermes: delete failed")))
        (when (get-buffer "*Hermes Sessions*")
          (kill-buffer "*Hermes Sessions*"))))))

(ert-deftest hermes-sessions-list-renders-and-releases-shared-client ()
  "Listing acquires a shared client, renders rows, then releases it."
  (let (listed stopped)
    (cl-letf (((symbol-function 'hermes-browser--existing-client) (lambda () nil))
              ((symbol-function 'hermes-dashboard-transport-acquire)
               (lambda (&rest _) 'fake-client))
              ((symbol-function 'hermes-dashboard-transport-release)
               (lambda (client &rest _) (setq stopped client)))
              ((symbol-function 'hermes-dashboard-transport-session-list)
               (lambda (client &rest args)
                 (setq listed client)
                 (funcall (plist-get args :resolve)
                          '((sessions
                             . (((id . "s1") (title . "First") (message_count . 3))
                                ((id . "s2") (title . "Second") (message_count . 0)))))))))
      (unwind-protect
          (progn
            (hermes-list-sessions)
            (should (eq listed 'fake-client))
            (should (eq stopped 'fake-client))
            (with-current-buffer "*Hermes Sessions*"
              (should (derived-mode-p 'hermes-sessions-mode))
              (should (equal (mapcar #'car tabulated-list-entries)
                             '(("" . "s1") ("" . "s2"))))))
        (when (get-buffer "*Hermes Sessions*")
          (kill-buffer "*Hermes Sessions*"))))))


(ert-deftest hermes-sessions-list-merges-live-and-stored-sessions ()
  "The default listing adds stored sessions the live feed does not carry."
  (let (scopes)
    (cl-letf (((symbol-function 'hermes-browser--existing-client)
               (lambda () nil))
              ((symbol-function 'hermes-dashboard-transport-acquire)
               (lambda (&rest _) 'fake-client))
              ((symbol-function 'hermes-dashboard-transport-release)
               #'ignore)
              ((symbol-function 'hermes-dashboard-transport-session-list)
               (lambda (_client &rest args)
                 (let ((scope (or (plist-get args :scope) "live")))
                   (push scope scopes)
                   (funcall (plist-get args :resolve)
                            (if (equal scope "stored")
                                '((sessions
                                   . (((id . "s1") (title . "Duplicate")
                                       (message_count . 0))
                                      ((id . "s2") (title . "Stored only")
                                       (message_count . 2))))
                                  (scope . "stored"))
                              '((sessions
                                 . (((id . "s1") (title . "Live")
                                     (message_count . 3))))
                                (scope . "live"))))))))
      (unwind-protect
          (progn
            (hermes-list-sessions)
            (should (equal (sort (copy-sequence scopes) #'string<)
                           '("live" "stored")))
            (with-current-buffer "*Hermes Sessions*"
              (should (equal (mapcar #'car tabulated-list-entries)
                             '(("" . "s1") ("" . "s2"))))
              (should (equal (hermes-transport--get
                              (gethash '("" . "s1")
                                       hermes-sessions--session-map)
                              'title)
                             "Live"))
              (should (equal (hermes-transport--get
                              (gethash '("" . "s2")
                                       hermes-sessions--session-map)
                              'title)
                             "Stored only"))))
        (when (get-buffer "*Hermes Sessions*")
          (kill-buffer "*Hermes Sessions*"))))))

(ert-deftest hermes-sessions-list-tolerates-refused-stored-listing ()
  "A gateway refusing the stored scope still lists the live feed."
  (cl-letf (((symbol-function 'hermes-browser--existing-client)
             (lambda () nil))
            ((symbol-function 'hermes-dashboard-transport-acquire)
             (lambda (&rest _) 'fake-client))
            ((symbol-function 'hermes-dashboard-transport-release)
             #'ignore)
            ((symbol-function 'hermes-dashboard-transport-session-list)
             (lambda (_client &rest args)
               (if (equal (plist-get args :scope) "stored")
                   (funcall (plist-get args :reject)
                            "Unknown parameter: scope")
                 (funcall (plist-get args :resolve)
                          '((sessions
                             . (((id . "s1") (title . "Live")
                                 (message_count . 3))))))))))
    (unwind-protect
        (progn
          (hermes-list-sessions)
          (with-current-buffer "*Hermes Sessions*"
            (should (equal (mapcar #'car tabulated-list-entries)
                           '(("" . "s1"))))))
      (when (get-buffer "*Hermes Sessions*")
        (kill-buffer "*Hermes Sessions*")))))

(defun hermes-sessions-test--page (size offset)
  "Return a released-shape chronological history page of SIZE at OFFSET."
  (let ((messages (cl-loop for n from offset below (min size (+ offset 500))
                           collect `((role . "user")
                                     (content . ,(format "ROW-%04d" n))))))
    `((session_id . "stored") (messages . ,messages)
      (pagination . ((limit . 500) (offset . ,offset) (order . "oldest")
                     (returned . ,(length messages)))))))

(ert-deftest hermes-sessions-export-pages-public-list-and-cached-detail ()
  "Export every ordered row, even when a detail cache holds only the tail."
  (dolist (detail '(nil t))
    (dolist (size '(0 500 600))
      (let* ((file (make-temp-file "hermes-export-"))
             (client (make-hermes-dashboard-transport-client
                      :host "127.0.0.1" :port 9119 :token "fixture"))
             (session '((id . "stored") (profile . "work")))
             (offsets nil)
             (releases 0)
             (hermes-dashboard-transport-http-request-async-function
              (lambda (url &rest _)
                (should (string-match-p "profile=work" url))
                (let* ((explicit (string-match "offset=\\([0-9]+\\)" url))
                       (offset (if explicit
                                   (string-to-number (match-string 1 url)) 100)))
                  (push offset offsets)
                  (hermes--promise-resolved
                   (list :status 200 :body (hermes-sessions-test--page size offset)))))))
        (unwind-protect
            (cl-letf (((symbol-function 'hermes-browser--with-client)
                       (lambda (fn)
                         (funcall fn client (lambda () (cl-incf releases))))))
              (with-temp-buffer
                (if detail
                    (hermes-sessions--render-detail-contents
                     session '(((role . "user") (content . "CACHED-TAIL"))) size)
                  (hermes-sessions-mode)
                  (hermes-sessions--render `((sessions . (,session)))))
                (goto-char (point-min))
                (hermes-sessions-export file))
              (with-temp-buffer
                (insert-file-contents file)
                (goto-char (point-min))
                (let (rows)
                  (while (re-search-forward "ROW-[0-9]+" nil t)
                    (push (match-string 0) rows))
                  (should (equal (nreverse rows)
                                 (cl-loop for n below size collect (format "ROW-%04d" n))))))
              (should (= releases 1))
              (should (equal (nreverse offsets) (if (< size 500) '(0) '(0 500)))))
          (delete-file file))))))

(ert-deftest hermes-sessions-export-stops-on-retirement-or-page-error ()
  "A failed or retired multi-page export never writes a partial artifact."
  (dolist (retirement '(error generation mode instance client))
    (let* ((client (make-hermes-dashboard-transport-client
                    :host "127.0.0.1" :port 9119 :token "fixture"))
           (pending (hermes--promise-make))
           (calls 0) (releases 0) exported
           (hermes-dashboard-transport-http-request-async-function
            (lambda (_url &rest _)
              (cl-incf calls)
              (if (= calls 1) pending (hermes--promise-rejected "page failed")))))
      (cl-letf (((symbol-function 'hermes-browser--with-client)
                 (lambda (fn) (funcall fn client (lambda () (cl-incf releases)))))
                ((symbol-function 'hermes-sessions--write-export)
                 (lambda (&rest _) (setq exported t))))
        (with-temp-buffer
          (hermes-sessions-mode)
          (hermes-browser--own-instance '("test" . "http://127.0.0.1:9119"))
          (hermes-sessions--render
           '((sessions . (((id . "stored") (profile . "work"))))))
          (goto-char (point-min))
          (hermes-sessions-export "unused.md")
          (pcase retirement
            ('generation (hermes-browser--next-request-generation))
            ('mode (fundamental-mode))
            ('instance (setq hermes-instance '("other" . "http://other")))
            ('client (cl-incf (hermes-dashboard-transport-client-generation client))))
          (hermes--promise-resolve
           pending (list :status 200 :body (hermes-sessions-test--page 600 0)))
          (should-not exported)
          (should (= calls (if (eq retirement 'error) 2 1)))
          (should (= releases 1)))))))

(ert-deftest hermes-sessions-catalogue-refresh-rebuilds-public-windows ()
  "Native g starts at zero and removes stale rows after Next window."
  (let ((responses
         '(((total . 200) (sessions . (((id . "old") (profile . "work"))
                                      ((id . "pin") (profile . "work")))))
           ((total . 200) (sessions . (((id . "later") (profile . "work"))
                                      ((id . "pin") (profile . "work")))))
           ((total . 2) (sessions . (((id . "old") (profile . "work") (title . "Renamed"))
                                    ((id . "new") (profile . "work")))))
           ((total . 0) (sessions . nil))))
        offsets)
    (cl-letf (((symbol-function 'hermes-browser--with-client)
               (lambda (fn) (funcall fn 'fixture #'ignore)))
              ((symbol-function 'read-string) (lambda (&rest _) "work"))
              ((symbol-function 'hermes-sessions--rest)
               (lambda (_client _method _path &optional _body query)
                 (push (alist-get 'offset query) offsets)
                 (hermes--promise-resolved (pop responses)))))
      (with-temp-buffer
        (hermes-sessions-mode)
        (call-interactively (key-binding (kbd "l")))
        (goto-char (point-min))
        (search-forward "old")
        (beginning-of-line)
        (call-interactively (key-binding (kbd ">")))
        (should (= (length tabulated-list-entries) 3))
        (call-interactively (key-binding (kbd "g")))
        (should (equal (sort (mapcar #'car tabulated-list-entries)
                             (lambda (a b) (string< (cdr a) (cdr b))))
                       '(("work" . "new") ("work" . "old"))))
        (should (equal (tabulated-list-get-id) '("work" . "old")))
        (should (equal (hermes-transport--get
                        (gethash '("work" . "old") hermes-sessions--session-map) 'title)
                       "Renamed"))
        (call-interactively (key-binding (kbd "g")))
        (should-not tabulated-list-entries)
        (should (equal (nreverse offsets) '(0 100 0 0)))))))


(ert-deftest hermes-sessions-export-rejects-inconsistent-page-evidence ()
  "Do not export repeated windows or changed resolved session identities."
  (dolist (fault '(offset order returned session missing))
    (let* ((client (make-hermes-dashboard-transport-client
                    :host "127.0.0.1" :port 9119 :token "fixture"))
           (calls 0) exported
           (hermes-dashboard-transport-http-request-async-function
            (lambda (_url &rest _)
              (cl-incf calls)
              (let ((page (copy-tree
                           (hermes-sessions-test--page 600 (if (= calls 1) 0 500)))))
                (when (= calls 2)
                  (pcase fault
                    ('session (setf (alist-get 'session_id page) "successor"))
                    ('missing (setf (alist-get 'pagination page) nil))
                    (_ (setf (alist-get fault (alist-get 'pagination page)) -1))))
                (hermes--promise-resolved (list :status 200 :body page))))))
      (cl-letf (((symbol-function 'hermes-browser--with-client)
                 (lambda (fn) (funcall fn client #'ignore)))
                ((symbol-function 'hermes-sessions--write-export)
                 (lambda (&rest _) (setq exported t))))
        (with-temp-buffer
          (hermes-sessions-mode)
          (hermes-sessions--render
           '((sessions . (((id . "stored") (profile . "work"))))))
          (goto-char (point-min))
          (hermes-sessions-export "unused.md")
          (should (= calls 2))
          (should-not exported))))))


(ert-deftest hermes-sessions-view-pages-through-default-client-acquisition ()
  "A cold default-instance view loads all pages without phantom ownership."
  (let* ((hermes-instances nil)
         (client (make-hermes-dashboard-transport-client
                  :host "127.0.0.1" :port 9119 :token "fixture"))
         (releases 0)
         (hermes-dashboard-transport-http-request-async-function
          (lambda (url &rest _)
            (let ((offset (if (string-match "offset=\\([0-9]+\\)" url)
                              (string-to-number (match-string 1 url)) 100)))
              (hermes--promise-resolved
               (list :status 200 :body (hermes-sessions-test--page 600 offset)))))))
    (cl-letf (((symbol-function 'hermes-browser--existing-client) (lambda () nil))
              ((symbol-function 'hermes-dashboard-transport-acquire)
               (lambda (&rest _) client))
              ((symbol-function 'hermes-dashboard-transport-release)
               (lambda (owner) (should (eq owner client)) (cl-incf releases)))
              ((symbol-function 'pop-to-buffer) #'ignore))
      (unwind-protect
          (progn
            (with-temp-buffer
              (hermes-sessions-mode)
              (hermes-sessions--render
               '((sessions . (((id . "stored") (profile . "work"))))))
              (goto-char (point-min))
              (hermes-sessions-view))
            (with-current-buffer "*Hermes Session: work/stored*"
              (should (= (length hermes-sessions--detail-messages) 600))
              (should (equal hermes-sessions--detail-count 600))
              (should (string-match-p "ROW-0000" (buffer-string)))
              (should (string-match-p "ROW-0599" (buffer-string))))
            (should (= releases 1)))
        (when (get-buffer "*Hermes Session: work/stored*")
          (kill-buffer "*Hermes Session: work/stored*"))))))

(ert-deftest hermes-sessions-detail-updates-preserve-reading-windows ()
  "Refresh, rename and reopening history retain all readers, not just point."
  (dolist (action '(refresh rename reopen))
    (let* ((instance '("remote" . "https://hermes.example.test"))
           (hermes-instances (list instance))
           (session '((id . "reader") (title . "cockpit: client")))
           (messages (cl-loop for i below 40
                              collect `((role . "assistant")
                                        (text . ,(format "History line %02d" i)))))
           (buffer (hermes-sessions--render-detail
                    session messages 40 nil instance))
           resolve released)
      (cl-letf (((symbol-function 'hermes-browser--existing-client) (lambda () nil))
                ((symbol-function 'hermes-dashboard-transport-acquire)
                 (lambda (&rest _) 'fake-client))
                ((symbol-function 'hermes-dashboard-transport-release)
                 (lambda (&rest _) (setq released t)))
                ((symbol-function 'hermes-dashboard-transport-session-history)
                 (lambda (_client _id &rest args)
                   (setq resolve (plist-get args :resolve))))
                ((symbol-function 'hermes-dashboard-transport-session-title)
                 (lambda (_client &rest args)
                   (setq resolve (plist-get args :resolve))))
                ((symbol-function 'read-string)
                 (lambda (&rest _) "cockpit: renamed client")))
        (unwind-protect
            (save-window-excursion
              (delete-other-windows)
              (switch-to-buffer buffer)
              (let ((other (split-window-below)))
                (set-window-buffer other buffer)
                (with-current-buffer buffer
                  (should (= (point) (point-min)))
                  (when (eq action 'refresh)
                    (call-interactively (key-binding (kbd "g"))))
                  ;; Move after dispatch too: the response must preserve where
                  ;; the reader is now, not where the request began.
                  (goto-char (point-min))
                  (forward-line 21)
                  (move-to-column 4)
                  (set-window-start (selected-window)
                                    (save-excursion (forward-line -4) (point)) t)
                  (set-window-point other
                                    (save-excursion (forward-line 30) (point)))
                  (set-window-start other
                                    (save-excursion (forward-line 26) (point)) t)
                  (let ((position (hermes-browser--reading-position (point)))
                        (windows (mapcar
                                  (lambda (window)
                                    (list window
                                          (hermes-browser--reading-position
                                           (window-start window))
                                          (hermes-browser--reading-position
                                           (window-point window))))
                                  (list (selected-window) other))))
                    (pcase action
                      ('refresh
                       (funcall resolve
                                `((count . 41)
                                  (messages . ,(append messages
                                                       '(((role . "assistant")
                                                          (text . "New result")))))))
                       (should (string-match-p "New result" (buffer-string))))
                      ('rename
                       (hermes-sessions-rename)
                       (funcall resolve '((ok . t)))
                       (should (string-match-p "cockpit: renamed client"
                                               (buffer-string))))
                      ('reopen
                       (hermes-sessions--render-detail
                        session messages 40 nil instance)))
                    (should (equal position
                                   (hermes-browser--reading-position (point))))
                    (dolist (entry windows)
                      (should (equal (cadr entry)
                                     (hermes-browser--reading-position
                                      (window-start (car entry)))))
                      (should (equal (caddr entry)
                                     (hermes-browser--reading-position
                                      (window-point (car entry))))))
                    (unless (eq action 'reopen) (should released))))))
          (when (buffer-live-p buffer) (kill-buffer buffer)))))))

(ert-deftest hermes-sessions-mutations-send-snapshot-identity ()
  "Browser edits use the selected profile's revision and generation."
  (let (ids)
    (dolist (action '(hermes-sessions-delete hermes-sessions-archive
                     hermes-sessions-unarchive hermes-sessions-rename
                     hermes-sessions-pin hermes-sessions-unpin))
      (let ((client (make-hermes-dashboard-transport-client
                     :host "127.0.0.1" :port 9119 :token "fixture")) requests)
        (cl-letf (((symbol-function 'hermes-browser--with-client)
                   (lambda (fn) (funcall fn client #'ignore)))
                  ((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                  ((symbol-function 'read-string) (lambda (&rest _) "Renamed"))
                  ((symbol-function 'hermes-dashboard-transport-api-request-async)
                   (lambda (method path &rest args)
                     (push (list method path args) requests)
                     (hermes--promise-resolved
                      (if (string-suffix-p "/mutation-snapshot" path)
                          '((session_id . "s/1") (exists . t)
                            (runtime_revision . 7) (runtime_generation . 3))
                        '((id . "s/1") (profile . "work") (pinned . t)))))))
          (with-temp-buffer
            (hermes-sessions-mode)
            (hermes-sessions--render
             '((sessions . (((id . "s/1") (profile . "work"))))))
            (goto-char (point-min))
            (call-interactively action)))
        (setq requests (nreverse requests))
        (should (equal (caar requests) "GET"))
        (should (equal (cadar requests) "/api/sessions/s%2F1/mutation-snapshot"))
        (should (equal (plist-get (caddar requests) :query) '((profile . "work"))))
        (let* ((write (cadr requests))
               (identity (plist-get (caddr write)
                                    (if (eq action 'hermes-sessions-delete)
                                        :query :body))))
          (should (equal (car write)
                         (if (eq action 'hermes-sessions-delete) "DELETE" "PATCH")))
          (should (equal (cadr write) "/api/sessions/s%2F1"))
          (should (equal (alist-get 'profile identity) "work"))
          (should (equal (alist-get 'expected_revision identity) 7))
          (should (equal (alist-get 'expected_generation identity) 3))
          (should (stringp (alist-get 'request_id identity)))
          (push (alist-get 'request_id identity) ids))))
    (should (= (length (delete-dups ids)) 6))))

(ert-deftest hermes-sessions-mutation-refusals-never-retry ()
  "Invalid snapshots and read failures refuse writes; conflicts never retry."
  (dolist (result '(((session_id . "s1") (exists . t)
                    (runtime_revision . 0) (runtime_generation . 0))
                   ((session_id . "other") (exists . t)
                    (runtime_revision . 0) (runtime_generation . 0))
                   ((session_id . "s1") (exists . :false)
                    (runtime_revision . 0) (runtime_generation . nil))
                   ((session_id . "s1") (exists . t) (runtime_revision . -1))
                   "Hermes dashboard request failed (HTTP 404): Session not found"
                   "Hermes dashboard request failed (HTTP 503): storage_unavailable"))
    (let ((writes 0) promise)
      (cl-letf (((symbol-function 'hermes-dashboard-transport-api-request-async)
                 (lambda (method _path &rest _args)
                   (if (equal method "GET")
                       (if (stringp result) (hermes--promise-rejected result)
                         (hermes--promise-resolved result))
                     (cl-incf writes)
                     (hermes--promise-rejected "revision_conflict")))))
        (setq promise (hermes-sessions--rest 'client "PATCH" "/api/sessions/s1"
                                              '((archived . t)))))
      (should (eq (hermes--promise-state promise) 'rejected))
      (should (= writes (if (equal result '((session_id . "s1") (exists . t)
                                          (runtime_revision . 0)
                                          (runtime_generation . 0))) 1 0))))))

(ert-deftest hermes-sessions-mutation-snapshot-retains-dispatch-guard ()
  "A delayed snapshot keeps its originating guard through the write."
  (let* ((pending (hermes--promise-make))
         (guard (lambda () nil)) seen)
    (cl-letf (((symbol-function 'hermes-dashboard-transport-api-request-async)
               (lambda (method _path &rest args)
                 (if (equal method "GET")
                     (progn (should (eq (plist-get args :current-p) guard)) pending)
                   (setq seen hermes-dashboard-transport--api-dispatch-guard)
                   (hermes--promise-rejected "Retired browser operation")))))
      (let ((hermes-dashboard-transport--api-dispatch-guard guard))
        (hermes-sessions--rest 'client "DELETE" "/api/sessions/s1"))
      (hermes--promise-resolve
       pending '((session_id . "s1") (exists . t)
                 (runtime_revision . 0) (runtime_generation . 0)))
      (should (eq seen guard)))))

(ert-deftest hermes-sessions-resume-choice-offers-titles-with-timestamp ()
  "The resume prompt annotates titles with the start timestamp alone."
  (let* ((sessions '(((id . "s1") (title . "First") (message_count . 3)
                      (started_at . 1770000000))
                     ((id . "s2") (title . "Second") (message_count . 0)
                      (started_at . "2026-02-02T02:40:00+0000"))))
         (rows-cell (list (hermes-sessions--resume-rows sessions)))
         (table (hermes-sessions--resume-table rows-cell))
         (annotation (completion-metadata-get
                      (completion-metadata "" table nil) 'annotation-function))
         (zone (current-time-zone)))
    (unwind-protect
        (progn
          (set-time-zone-rule "UTC0")
          (should (equal (all-completions "" table) '("First" "Second")))
          (should (equal (substring-no-properties (funcall annotation "First"))
                         "  2026-02-02 02:40:00"))
          (should (eq (get-text-property 2 'face (funcall annotation "First"))
                      'completions-annotations))
          ;; An ISO 8601 string is parsed and reformatted, not passed through.
          (should (equal
                   (substring-no-properties (funcall annotation "Second"))
                   "  2026-02-02 02:40:00")))
      (set-time-zone-rule zone))
    ;; A session with no usable start time carries no annotation at all.
    (setcar rows-cell '((("Third" . ((id . "s3") (title . "Third"))))))
    (should-not (funcall annotation "Third"))
    (setcar rows-cell '((("Fourth" . ((id . "s4") (title . "Fourth")
                                      (started_at . "not a time"))))))
    (should-not (funcall annotation "Fourth"))
    ;; The table reads the live cell, so rows landing after it was built show up.
    (setcar rows-cell nil)
    (should-not (all-completions "" table))))

(ert-deftest hermes-sessions-resume-rows-disambiguate-shared-titles ()
  "Repeated titles gain a bracketed id so every session stays selectable."
  (let ((rows (hermes-sessions--resume-rows
               '(((id . "abcdefgh1234") (title . "Same"))
                 ((id . "xyz987654321") (title . "Same"))
                 ((id . "untitled-id") (message_count . 1))))))
    (should (equal (mapcar #'car rows)
                   '("Same [abcdefgh]" "Same [xyz98765]" "untitled-id")))
    (should (equal (mapcar (lambda (row) (hermes-sessions--id (cdr row)))
                           rows)
                   '("abcdefgh1234" "xyz987654321" "untitled-id")))))

(ert-deftest hermes-sessions-resume-rows-strip-canonical-title-suffix ()
  "Canonical Emacs-Hermes titles show only their label in the resume list."
  (let ((rows (hermes-sessions--resume-rows
               '(((id . "abcdefgh1234")
                  (title . ".emacs.d--20261227T201945.287763Z--emacs"))
                 ((id . "xyz987654321")
                  (title . ".emacs.d--20261227T181106.172569Z--emacs"))
                 ((id . "foreign-id") (title . "Plain title"))))))
    (should (equal (mapcar #'car rows)
                   '(".emacs.d [abcdefgh]" ".emacs.d [xyz98765]"
                     "Plain title")))
    (should (equal (mapcar (lambda (row) (hermes-sessions--id (cdr row)))
                           rows)
                   '("abcdefgh1234" "xyz987654321" "foreign-id")))))

(ert-deftest hermes-sessions-resume-choice-loads-the-list-before-prompting ()
  "The listing lands before the prompt opens, announced in the echo area."
  (let* ((sessions '(((id . "s1") (title . "First") (message_count . 2))
                     ((id . "s2") (title . "Second") (message_count . 7)
                      (profile . "work"))))
         (messages nil)
         (candidates nil))
    (cl-letf (((symbol-function 'message)
               (lambda (format-string &rest args)
                 (when format-string
                   (push (apply #'format format-string args) messages))))
              ((symbol-function 'hermes-sessions--resume-sessions)
               (lambda (_client) (hermes--promise-make)))
              ((symbol-function 'hermes-browser--run-on-client)
               (lambda (make-promise on-success &optional _on-error)
                 (let ((promise (funcall make-promise 'fake-client)))
                   (run-at-time 0.05 nil
                                (lambda () (hermes--promise-resolve promise sessions)))
                   (hermes--promise-then promise on-success))))
              ((symbol-function 'completing-read)
               (lambda (_prompt collection &rest _)
                 (setq candidates (all-completions "" collection))
                 "Second")))
      (should (equal (hermes-sessions--read-resume-choice) (cadr sessions)))
      (should (equal candidates '("First" "Second")))
      (should (member hermes-sessions--resume-loading-message messages)))))

(ert-deftest hermes-sessions-resume-choice-times-out-into-an-id-prompt ()
  "A listing that never answers gives up and accepts a session id."
  (let ((hermes-dashboard-transport-http-timeout 0.1)
        (messages nil) (candidates 'unset))
    (cl-letf (((symbol-function 'message)
               (lambda (format-string &rest args)
                 (when format-string
                   (push (apply #'format format-string args) messages))))
              ((symbol-function 'hermes-sessions--resume-sessions)
               (lambda (_client) (hermes--promise-make)))
              ((symbol-function 'hermes-browser--run-on-client)
               (lambda (make-promise on-success &optional _on-error)
                 (hermes--promise-then (funcall make-promise 'fake-client)
                                       on-success)))
              ((symbol-function 'completing-read)
               (lambda (_prompt collection &rest _)
                 (setq candidates (all-completions "" collection))
                 "typed-id")))
      (should (equal (hermes-sessions--read-resume-choice) '((id . "typed-id"))))
      (should-not candidates)
      (should (member "Session list timed out; enter a session id" messages)))))

(ert-deftest hermes-sessions-resume-choice-accepts-an-unlisted-id ()
  "Typed text that names no candidate resumes as a session id."
  (cl-letf (((symbol-function 'hermes-browser--run-on-client)
             (lambda (&rest _) (user-error "dashboard unreachable")))
            ((symbol-function 'completing-read) (lambda (&rest _) " unlisted-session ")))
    (should (equal (hermes-sessions--read-resume-choice)
                   '((id . "unlisted-session"))))))

(provide 'hermes-sessions-tests)
;;; hermes-sessions-tests.el ends here
