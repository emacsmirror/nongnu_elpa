;;; hermes-transport-tests.el --- transport tests for hermes-el  -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'hermes-test-helpers)
(require 'url-http)

(defun hermes-test--bootstrap-reply (peer token &optional status headers body)
  "Send PEER a bootstrap containing TOKEN with optional STATUS, HEADERS, BODY."
  (let ((body (or body (format "<script>window.__HERMES_SESSION_TOKEN__=%s;window.__HERMES_AUTH_REQUIRED__=false;</script>"
                              (json-encode token)))))
    (process-send-string
     peer (format "HTTP/1.1 %d Test\r\nContent-Type: text/html\r\nContent-Length: %d\r\nConnection: close\r\n%s\r\n%s"
                  (or status 200) (string-bytes body) (or headers "") body))))

(ert-deftest hermes-transport-discovery-public-attach ()
  "Attach without configured credentials using the released root handshake."
  (let ((process-environment nil)
        (url-proxy-services nil)
        (hermes-dashboard-transport-ready-timeout nil)
        opened events client)
    (hermes-test--with-http-server
     (lambda (peer request)
       (if (string-prefix-p "GET /api/status " request)
           (hermes-test--http-reply peer 200 "{\"auth_required\":false}")
         (hermes-test--bootstrap-reply peer "fixture-auto-token")))
     (lambda (base)
       (cl-letf (((symbol-function 'auth-source-search) (lambda (&rest _) nil)))
         (let ((hermes-dashboard-transport-websocket-open-function
                (lambda (url _client) (setq opened url) 'fixture-socket)))
           (unwind-protect
               (progn
                 (setq client (hermes-dashboard-transport-start
                               :start-mode 'remote :remote-url base
                               :remote-auth-method 'auto
                               :callback (lambda (event) (push event events))))
                 (hermes-test--http-wait
                  (lambda () (or opened
                                 (eq (hermes--promise-state
                                      (hermes-dashboard-transport-client-ready-promise client))
                                     'rejected))))
                 (ert-info ((format "Readiness: %S"
                                    (hermes--promise-value
                                     (hermes-dashboard-transport-client-ready-promise client))))
                   (should (equal opened (concat "ws" (substring base 4)
                                                 "/api/ws?token=fixture-auto-token"))))
                 (should-not (getenv "HERMES_DASHBOARD_SESSION_TOKEN"))
                 (should-not (string-match-p "fixture-auto-token" (format "%S" events))))
             (when client (hermes-dashboard-transport-stop client)))))))))

(ert-deftest hermes-transport-discovery-webapp-token-file ()
  "Attach to a Hermes 1.x Webapp using its private session-token file."
  (let* ((home (make-temp-file "hermes-webapp-home-" t))
         (token (concat "webapp" (make-string 37 ?t)))
         (token-file (expand-file-name "webapp/session-token" home))
         (process-environment (list (concat "HERMES_HOME=" home)))
         (url-proxy-services nil)
         (hermes-dashboard-transport-ready-timeout nil)
         opened events client)
    (unwind-protect
        (progn
          (make-directory (file-name-directory token-file) t)
          (with-temp-file token-file (insert token "\n"))
          (set-file-modes token-file #o600)
          (hermes-test--with-http-server
           (lambda (peer request)
             (if (string-prefix-p "GET /api/status " request)
                 (hermes-test--http-reply peer 200 "{\"auth_required\":false}")
               (hermes-test--bootstrap-reply
                peer token 200 nil
                (concat "<script>window.__HERMES_AUTH_REQUIRED__=false;"
                        "window.__HERMES_UI_SURFACE__=\"webapp\";</script>"))))
           (lambda (base)
             (cl-letf (((symbol-function 'auth-source-search)
                        (lambda (&rest _) nil)))
               (let ((hermes-dashboard-transport-websocket-open-function
                      (lambda (url _client) (setq opened url) 'fixture-socket)))
                 (unwind-protect
                     (progn
                       (setq client (hermes-dashboard-transport-start
                                     :start-mode 'remote :remote-url base
                                     :remote-auth-method 'auto
                                     :callback (lambda (event) (push event events))))
                       (hermes-test--http-wait
                        (lambda () (or opened
                                       (eq (hermes--promise-state
                                            (hermes-dashboard-transport-client-ready-promise client))
                                           'rejected))))
                       (ert-info ((format "Readiness: %S"
                                          (hermes--promise-value
                                           (hermes-dashboard-transport-client-ready-promise client))))
                         (should (equal opened (concat "ws" (substring base 4)
                                                       "/api/ws?token=" token)))
                         (should (eq (hermes-dashboard-transport-client-credential-kind client)
                                     'discovered-token))
                         (should-not (hermes-dashboard-transport-client-credential-reusable-p client)))
                       (should-not (string-match-p (regexp-quote token) (format "%S" events))))
                   (when client (hermes-dashboard-transport-stop client))))))))
      (delete-directory home t))))

(ert-deftest hermes-transport-discovery-webapp-status-hermes-home ()
  "Discover the Webapp credential from the home reported by /api/status."
  (let* ((home (make-temp-file "hermes-webapp-home-" t))
         (token (concat "status" (make-string 37 ?h)))
         (token-file (expand-file-name "webapp/session-token" home))
         (process-environment nil)
         (url-proxy-services nil)
         (hermes-dashboard-transport-ready-timeout nil)
         opened client)
    (unwind-protect
        (progn
          (make-directory (file-name-directory token-file) t)
          (with-temp-file token-file (insert token "\n"))
          (set-file-modes token-file #o600)
          (hermes-test--with-http-server
           (lambda (peer request)
             (if (string-prefix-p "GET /api/status " request)
                 (hermes-test--http-reply
                  peer 200 (json-encode `((auth_required . :json-false)
                                          (hermes_home . ,home))))
               (hermes-test--bootstrap-reply
                peer token 200 nil
                (concat "<script>window.__HERMES_AUTH_REQUIRED__=false;"
                        "window.__HERMES_UI_SURFACE__=\"webapp\";</script>"))))
           (lambda (base)
             (cl-letf (((symbol-function 'auth-source-search)
                        (lambda (&rest _) nil)))
               (let ((hermes-dashboard-transport-websocket-open-function
                      (lambda (url _client) (setq opened url) 'fixture-socket)))
                 (unwind-protect
                     (progn
                       (setq client (hermes-dashboard-transport-start
                                     :start-mode 'remote :remote-url base
                                     :remote-auth-method 'auto))
                       (hermes-test--http-wait
                        (lambda () (or opened
                                       (eq (hermes--promise-state
                                            (hermes-dashboard-transport-client-ready-promise client))
                                           'rejected))))
                       (ert-info ((format "Readiness: %S"
                                          (hermes--promise-value
                                           (hermes-dashboard-transport-client-ready-promise client))))
                         (should (equal opened (concat "ws" (substring base 4)
                                                       "/api/ws?token=" token)))))
                   (when client (hermes-dashboard-transport-stop client))))))))
      (delete-directory home t))))

(ert-deftest hermes-transport-discovery-webapp-token-file-unsafe ()
  "Refuse Webapp credential files that are exposed, malformed, or not for a Webapp."
  (dolist (case '(world-readable malformed non-webapp))
    (let* ((home (make-temp-file "hermes-webapp-home-" t))
           (token (concat "webapp" (make-string 37 ?t)))
           (token-file (expand-file-name "webapp/session-token" home))
           (process-environment (list (concat "HERMES_HOME=" home)))
           (url-proxy-services nil)
           promise)
      (unwind-protect
          (progn
            (make-directory (file-name-directory token-file) t)
            (with-temp-file token-file
              (insert (if (eq case 'malformed) "short-token" token) "\n"))
            (set-file-modes token-file (if (eq case 'world-readable) #o644 #o600))
            (hermes-test--with-http-server
             (lambda (peer _request)
               (hermes-test--bootstrap-reply
                peer token 200 nil
                (concat "<script>window.__HERMES_AUTH_REQUIRED__=false;"
                        "window.__HERMES_UI_SURFACE__=\""
                        (if (eq case 'non-webapp) "dashboard" "webapp")
                        "\";</script>")))
             (lambda (base)
               (cl-letf (((symbol-function 'auth-source-search)
                          (lambda (&rest _) nil)))
                 (setq promise
                       (hermes-dashboard-transport--remote-token-auth-async
                        nil nil base))
                 (hermes-test--http-wait
                  (lambda () (not (eq (hermes--promise-state promise) 'pending))))
                 (should (eq (hermes--promise-state promise) 'rejected))
                 (should-not (string-match-p
                              (regexp-quote token)
                              (format "%S" (hermes--promise-value promise))))))))
        (delete-directory home t)))))

(ert-deftest hermes-transport-discovery-webapp-token-file-root-owner ()
  "The superuser may read a private Webapp token owned by another user."
  (let* ((home (make-temp-file "hermes-webapp-home-" t))
         (token (concat "webapp" (make-string 37 ?r)))
         (token-file (expand-file-name "webapp/session-token" home))
         (real-file-attributes (symbol-function 'file-attributes)))
    (unwind-protect
        (progn
          (make-directory (file-name-directory token-file) t)
          (with-temp-file token-file (insert token "\n"))
          (set-file-modes token-file #o600)
          (cl-letf (((symbol-function 'user-uid) (lambda () 0))
                    ((symbol-function 'file-attributes)
                     (lambda (name &optional id-format)
                       (let ((attributes
                              (funcall real-file-attributes name id-format)))
                         (when attributes
                           (setcar (nthcdr 2 attributes) 10000))
                         attributes))))
            (should (equal (hermes-dashboard-transport--webapp-token-file
                            token-file)
                           token))))
      (delete-directory home t))))

(ert-deftest hermes-transport-discovery-webapp-prompts-token-in-memory ()
  "Prompt for a missing Webapp token once and reuse it from process memory."
  (let* ((home (make-temp-file "hermes-webapp-home-" t))
         (token (concat "prompt" (make-string 37 ?p)))
         (prompts 0)
         (saved nil)
         (hermes-dashboard-transport--prompted-token-memory
          (make-hash-table :test #'equal))
         (process-environment (list (concat "HOME=" home)))
         (url-proxy-services nil)
         (noninteractive nil))
    (unwind-protect
        (hermes-test--with-http-server
         (lambda (peer request)
           (cond
            ((string-prefix-p "GET /api/profiles " request)
             (hermes-test--http-reply
              peer
              (if (string-match-p
                   (concat "X-Hermes-Session-Token: "
                           (regexp-quote token) "\r")
                   request)
                  200 401)
              "{}"))
            ((string-prefix-p "GET /api/status " request)
             (hermes-test--http-reply peer 200 "{\"auth_required\":false}"))
            (t
             (hermes-test--bootstrap-reply
              peer token 200 nil
              (concat "<script>window.__HERMES_AUTH_REQUIRED__=false;"
                      "window.__HERMES_UI_SURFACE__=\"webapp\";</script>")))))
         (lambda (base)
           (let ((hermes-dashboard-transport-token-prompt-function
                  (lambda (prompt)
                    (should (string-match-p "Hermes dashboard session token" prompt))
                    (cl-incf prompts)
                    token)))
             (cl-letf (((symbol-function 'auth-source-search)
                        (lambda (&rest _) nil))
                       ((symbol-function
                         'hermes-dashboard-transport--token-store-available-p)
                        (lambda () t))
                       ((symbol-function
                         'hermes-dashboard-transport--token-store-read)
                        (lambda (_url) nil))
                       ((symbol-function
                         'hermes-dashboard-transport--token-store-save)
                        (lambda (_url saved-token)
                          (setq saved saved-token))))
               (dolist (call '(1 2))
                 (let ((promise (hermes-dashboard-transport--remote-token-auth-async
                                 nil nil base)))
                   (hermes-test--http-wait
                    (lambda ()
                      (not (eq (hermes--promise-state promise) 'pending))))
                   (ert-info ((format "Call %s: %S" call
                                      (hermes--promise-value promise)))
                     (should (eq (hermes--promise-state promise) 'resolved))
                     (should (equal (plist-get (hermes--promise-value promise) :token)
                                    token)))))
               (should (= prompts 1))
               (should (equal saved token))))))
      (delete-directory home t))))

(ert-deftest hermes-transport-token-store-file-per-endpoint ()
  "Each dashboard endpoint maps to a unique encrypted token store file."
  (let ((hermes-dashboard-transport-token-store-directory
         "/tmp/hermes-token-store"))
    (let ((a (hermes-dashboard-transport--token-store-file
              "http://127.0.0.1:9119"))
          (b (hermes-dashboard-transport--token-store-file
              "http://127.0.0.1:9120"))
          (c (hermes-dashboard-transport--token-store-file
              "https://dashboard.example.org:9119"))
          (d (hermes-dashboard-transport--token-store-file
              "https://dashboard.example.org:9119/sub")))
      (should (string-suffix-p ".gpg" a))
      (should-not (equal a b))
      (should-not (equal a c))
      (should-not (equal a d))
      (should-not (equal c d))
      (should (equal a
                     (hermes-dashboard-transport--token-store-file
                      "http://127.0.0.1:9119/"))))))

(defun hermes-test--with-temp-gnupg (fn)
  "Call FN with a temporary home and GNUPGHOME holding one test key."
  (let* ((home (make-temp-file "hermes-token-store-" t))
         (gnupghome (expand-file-name "gnupg" home))
         (process-environment
          (append (list (concat "GNUPGHOME=" gnupghome)
                        (concat "HOME=" home))
                  process-environment)))
    (unwind-protect
        (progn
          (make-directory gnupghome t)
          (set-file-modes gnupghome #o700)
          (should (zerop (call-process
                          "gpg" nil nil nil "--batch" "--passphrase" ""
                          "--quick-gen-key"
                          "Hermes Test <hermes-test@example.invalid>"
                          "default" "default" "1d")))
          (funcall fn home))
      (when (executable-find "gpgconf")
        (call-process "gpgconf" nil nil nil "--homedir" gnupghome
                      "--kill" "all"))
      (delete-directory home t))))

(ert-deftest hermes-transport-token-store-gpg-roundtrip ()
  "Save a prompted token in an endpoint's GPG file and read it back."
  (skip-unless (executable-find "gpg"))
  (hermes-test--with-temp-gnupg
   (lambda (home)
     (let* ((store (expand-file-name "tokens" home))
            (hermes-dashboard-transport-token-store-directory store)
            (token (concat "stored" (make-string 37 ?s)))
            (prompts 0)
            (hermes-dashboard-transport--prompted-token-memory
             (make-hash-table :test #'equal))
            (hermes-dashboard-transport-token-prompt-function
             (lambda (_prompt) (cl-incf prompts) token))
            (noninteractive nil))
       (hermes-test--with-http-server
        (lambda (peer request)
          (if (string-prefix-p "GET /api/profiles " request)
              (hermes-test--http-reply
               peer
               (if (string-match-p
                    (concat "X-Hermes-Session-Token: " token "\r")
                    request)
                   200 401)
               "{}")
            (hermes-test--http-reply peer 404 "{}")))
        (lambda (base)
          (let ((promise
                 (hermes-dashboard-transport--prompted-session-token-async
                  base nil nil)))
            (hermes-test--http-wait
             (lambda ()
               (not (eq (hermes--promise-state promise) 'pending))))
            (should (eq (hermes--promise-state promise) 'resolved))
            (should (equal (hermes--promise-value promise) token)))
          (should (= prompts 1))
          (let ((file (hermes-dashboard-transport--token-store-file base)))
            (should (file-exists-p file))
            (should (equal (file-modes file) #o600))
            (should (equal (file-modes store) #o700))
            (should-not
             (string-match-p
              (regexp-quote token)
              (let ((file-name-handler-alist nil))
                (with-temp-buffer
                  (insert-file-contents file)
                  (buffer-string))))))
          ;; Fresh process memory validates the stored token and reuses it.
          (let ((hermes-dashboard-transport--prompted-token-memory
                 (make-hash-table :test #'equal))
                (hermes-dashboard-transport-token-prompt-function
                 (lambda (_prompt) (error "Unexpected token prompt"))))
            (let ((promise
                   (hermes-dashboard-transport--prompted-session-token-async
                    base nil nil)))
              (hermes-test--http-wait
               (lambda ()
                 (not (eq (hermes--promise-state promise) 'pending))))
              (should (eq (hermes--promise-state promise) 'resolved))
              (should (equal (hermes--promise-value promise) token))))))))))

(ert-deftest hermes-transport-token-store-without-gpg ()
  "Without GnuPG, prompted tokens stay in memory and write no store file."
  (let* ((store (make-temp-file "hermes-token-store-" t))
         (hermes-dashboard-transport-token-store-directory store)
         (base "http://127.0.0.1:9119")
         (token (concat "memory" (make-string 37 ?m)))
         (prompts 0)
         (hermes-dashboard-transport--prompted-token-memory
          (make-hash-table :test #'equal))
         (hermes-dashboard-transport-token-prompt-function
          (lambda (_prompt) (cl-incf prompts) token))
         (noninteractive nil))
    (unwind-protect
        (cl-letf (((symbol-function 'epg-make-context)
                   (lambda (&rest _)
                     (error "no usable configuration")))
                  ((symbol-function
                    'hermes-dashboard-transport--validate-session-token-async)
                   (lambda (_url _token _cancel)
                     (hermes--promise-resolved t))))
          (should-not (hermes-dashboard-transport--token-store-available-p))
          (should-not (hermes-dashboard-transport--token-store-read base))
          (should-error (hermes-dashboard-transport--token-store-save
                         base token)
                        :type 'user-error)
          (let ((promise
                 (hermes-dashboard-transport--prompted-session-token-async
                  base nil nil)))
            (should (eq (hermes--promise-state promise) 'resolved))
            (should (equal (hermes--promise-value promise) token)))
          (should (= prompts 1))
          (let ((promise
                 (hermes-dashboard-transport--prompted-session-token-async
                  base nil nil)))
            (should (eq (hermes--promise-state promise) 'resolved))
            (should (equal (hermes--promise-value promise) token)))
          (should (= prompts 1))
          (should-not (directory-files store nil "[^.]")))
      (delete-directory store t))))

(ert-deftest hermes-transport-token-store-reads-through-epa ()
  "The token store decrypts through EPA synchronously in a temp buffer."
  (let* ((store (make-temp-file "hermes-token-store-" t))
         (hermes-dashboard-transport-token-store-directory store)
         (base "http://127.0.0.1:9119")
         (token (concat "epa" (make-string 40 ?e)))
         (file (hermes-dashboard-transport--token-store-file base))
         (calls nil))
    (unwind-protect
        (progn
          (let ((file-name-handler-alist nil))
            (with-temp-file file (insert token "\n")))
          (cl-letf
              (((symbol-function
                 'hermes-dashboard-transport--token-store-available-p)
                (lambda () t))
               ((symbol-function 'epa-file-insert-file-contents)
                (lambda (visited &rest _)
                  (should (null buffer-file-name))
                  (push visited calls)
                  (insert token "\n")
                  (list visited (1+ (length token))))))
            (should (equal (hermes-dashboard-transport--token-store-read base)
                           token))
            (should (equal calls (list file)))))
      (delete-directory store t))))

(ert-deftest hermes-transport-token-store-invalid-reprompts ()
  "An invalid token store file is ignored, prompted again, and replaced."
  (skip-unless (executable-find "gpg"))
  (hermes-test--with-temp-gnupg
   (lambda (home)
     (let* ((store (expand-file-name "tokens" home))
            (hermes-dashboard-transport-token-store-directory store)
            (base "http://127.0.0.1:9119")
            (token (concat "replaced" (make-string 35 ?r)))
            (prompts 0)
            (hermes-dashboard-transport--prompted-token-memory
             (make-hash-table :test #'equal))
            (hermes-dashboard-transport-token-prompt-function
             (lambda (_prompt) (cl-incf prompts) token))
            (noninteractive nil)
            (file (hermes-dashboard-transport--token-store-file base)))
       (make-directory store t)
       (let ((file-name-handler-alist nil))
         (with-temp-file file
           (insert "not a valid encrypted token\n")))
       (should-not (hermes-dashboard-transport--token-store-read base))
       (cl-letf
           (((symbol-function
              'hermes-dashboard-transport--validate-session-token-async)
             (lambda (_url _token _cancel)
               (hermes--promise-resolved t))))
         (let ((promise
                (hermes-dashboard-transport--prompted-session-token-async
                 base nil nil)))
           (hermes-test--http-wait
            (lambda () (not (eq (hermes--promise-state promise) 'pending))))
           (should (eq (hermes--promise-state promise) 'resolved))
           (should (equal (hermes--promise-value promise) token))))
       (should (= prompts 1))
       (let ((hermes-dashboard-transport--prompted-token-memory
              (make-hash-table :test #'equal)))
         (should (equal (hermes-dashboard-transport--token-store-read base)
                        token)))))))

(ert-deftest hermes-transport-token-store-stale-token-reprompts ()
  "A stored token rejected by the server prompts again and is replaced."
  (skip-unless (executable-find "gpg"))
  (hermes-test--with-temp-gnupg
   (lambda (home)
     (let* ((store (expand-file-name "tokens" home))
            (hermes-dashboard-transport-token-store-directory store)
            (old-token (concat "stale" (make-string 38 ?o)))
            (token (concat "fresh" (make-string 38 ?f)))
            (prompts 0)
            (requests nil)
            (hermes-dashboard-transport--prompted-token-memory
             (make-hash-table :test #'equal))
            (hermes-dashboard-transport-token-prompt-function
             (lambda (_prompt) (cl-incf prompts) token))
            (noninteractive nil))
       (hermes-test--with-http-server
        (lambda (peer request)
          (push request requests)
          (if (string-prefix-p "GET /api/profiles " request)
              (hermes-test--http-reply
               peer
               (if (string-match-p
                    (concat "X-Hermes-Session-Token: " token "\r")
                    request)
                   200 401)
               "{}")
            (hermes-test--http-reply peer 404 "{}")))
        (lambda (base)
          (should (hermes-dashboard-transport--token-store-save
                   base old-token))
          (let ((promise
                 (hermes-dashboard-transport--prompted-session-token-async
                  base nil nil)))
            (hermes-test--http-wait
             (lambda ()
               (not (eq (hermes--promise-state promise) 'pending))))
            (should (eq (hermes--promise-state promise) 'resolved))
            (should (equal (hermes--promise-value promise) token)))
          (should (= prompts 1))
          (should (cl-some
                   (lambda (request)
                     (string-match-p
                      (concat "X-Hermes-Session-Token: "
                              (regexp-quote old-token) "\r")
                      request))
                   requests))
          (should (equal (hermes-dashboard-transport--token-store-read base)
                         token))))))))

(ert-deftest hermes-transport-token-store-rejected-prompt-retries ()
  "An invalid or server-rejected prompted token is announced and re-prompted."
  (let* ((store (make-temp-file "hermes-token-store-" t))
         (hermes-dashboard-transport-token-store-directory store)
         (bad (concat "wrong" (make-string 38 ?w)))
         (good (concat "right" (make-string 38 ?r)))
         (answers (list "not a token" bad good))
         (prompts 0)
         (messages nil)
         (saved nil)
         (hermes-dashboard-transport--prompted-token-memory
          (make-hash-table :test #'equal))
         (hermes-dashboard-transport-token-prompt-function
          (lambda (_prompt)
            (cl-incf prompts)
            (pop answers)))
         (noninteractive nil))
    (unwind-protect
        (hermes-test--with-http-server
         (lambda (peer request)
           (if (string-prefix-p "GET /api/profiles " request)
               (hermes-test--http-reply
                peer
                (if (string-match-p
                     (concat "X-Hermes-Session-Token: "
                             (regexp-quote good) "\r")
                     request)
                    200 401)
                "{}")
             (hermes-test--http-reply peer 404 "{}")))
         (lambda (base)
           (cl-letf (((symbol-function
                       'hermes-dashboard-transport--token-store-available-p)
                      (lambda () t))
                     ((symbol-function
                       'hermes-dashboard-transport--token-store-read)
                      (lambda (_url) nil))
                     ((symbol-function
                       'hermes-dashboard-transport--token-store-save)
                      (lambda (_url token) (setq saved token)))
                     ((symbol-function 'message)
                      (lambda (format-string &rest args)
                        (push (apply #'format format-string args) messages))))
             (let ((promise
                    (hermes-dashboard-transport--prompted-session-token-async
                     base nil nil)))
               (hermes-test--http-wait
                (lambda ()
                  (not (eq (hermes--promise-state promise) 'pending))))
               (ert-info ((format "Result: %S"
                                  (hermes--promise-value promise)))
                 (should (eq (hermes--promise-state promise) 'resolved))
                 (should (equal (hermes--promise-value promise) good))))
             (should (= prompts 3))
             (should (equal saved good))
             (should (cl-some (lambda (text)
                                (string-match-p
                                 "Invalid dashboard session token" text))
                              messages))
             (should (cl-some (lambda (text)
                                (string-match-p "rejected" text))
                              messages))
             (should
              (equal (gethash
                      (hermes-dashboard-transport--normalize-base-url base)
                      hermes-dashboard-transport--prompted-token-memory)
                     good)))))
      (delete-directory store t))))

(defun hermes-test--discovery-cache-lifetime (inside-call)
  "Check bootstrap disk isolation when delivery is INSIDE-CALL or deferred."
  (require 'url-cache)
  (let ((process-environment nil)
        (url-proxy-services nil)
        (url-automatic-caching t)
        (url-cache-directory (make-temp-file "hermes-bootstrap-cache-" t))
        (retrieve (symbol-function 'url-retrieve))
        peer)
    (unwind-protect
        (hermes-test--with-http-server
         (lambda (connection request)
           (if (string-prefix-p "GET /ordinary " request)
               (hermes-test--http-reply connection 200 "{\"ordinary\":true}")
             (setq peer connection)
             (when inside-call
               (hermes-test--bootstrap-reply
                peer "synthetic-cache-token" 200 "Cache-Control: no-store\r\n"))))
         (lambda (base)
           (cl-letf (((symbol-function 'auth-source-search) (lambda (&rest _) nil))
                     ((symbol-function 'url-retrieve)
                      (lambda (&rest args)
                        (let ((buffer (apply retrieve args)))
                          ;; Run the real socket callback before retrieval returns
                          ;; to cover the dynamic binding, not just buffer locals.
                          (when inside-call
                            (hermes-test--http-wait
                             (lambda () (not (buffer-live-p buffer)))))
                          buffer))))
             (let* ((promise (hermes-dashboard-transport--remote-token-auth-async
                              nil nil base))
                    (file (url-cache-create-filename (concat base "/"))))
               (should url-automatic-caching)
               (if inside-call
                   (should (eq (hermes--promise-state promise) 'resolved))
                 (should (eq (hermes--promise-state promise) 'pending))
                 (hermes-test--http-wait (lambda () peer))
                 ;; The caller's dynamic bindings have unwound before delivery.
                 (hermes-test--bootstrap-reply
                  peer "synthetic-cache-token" 200 "Cache-Control: no-store\r\n")
                 (hermes-test--http-wait
                  (lambda () (not (eq (hermes--promise-state promise) 'pending)))))
               (should (eq (hermes--promise-state promise) 'resolved))
               (should (equal (plist-get (hermes--promise-value promise) :token)
                              "synthetic-cache-token"))
               (should-not (file-exists-p file))
               (should-not (and (file-directory-p url-cache-directory)
                                (directory-files-recursively url-cache-directory ".")))
               (should url-automatic-caching)))
           ;; Ordinary requests still honor the ambient caching customization.
           (let ((promise (hermes-dashboard-transport--default-http-request-async
                           (concat base "/ordinary"))))
             (hermes-test--http-wait
              (lambda () (not (eq (hermes--promise-state promise) 'pending))))
             (should (eq (hermes--promise-state promise) 'resolved))
             (should (file-exists-p
                      (url-cache-create-filename (concat base "/ordinary"))))
             (should url-automatic-caching))))
      (delete-directory url-cache-directory t))))

(ert-deftest hermes-transport-discovery-cache-immediate ()
  "Bootstrap never caches an HTTP response delivered inside retrieval."
  (hermes-test--discovery-cache-lifetime t))

(ert-deftest hermes-transport-discovery-cache-deferred ()
  "Bootstrap never caches an HTTP response delivered after retrieval returns."
  (hermes-test--discovery-cache-lifetime nil))

(ert-deftest hermes-transport-discovery-rest-rotation ()
  "Retry a stale discovered GET once, but never replay mutations."
  (dolist (method '("GET" "POST"))
    (let ((process-environment nil)
          (url-proxy-services nil)
          (hermes-dashboard-transport--api-auth nil)
          (hermes-dashboard-transport-remote-auth-method 'auto)
          (roots 0) (writes 0) requests)
      (hermes-test--with-http-server
       (lambda (peer request)
         (push request requests)
         (cond
          ((string-prefix-p "GET /api/status " request)
           (hermes-test--http-reply peer 200 "{\"auth_required\":false}"))
          ((string-prefix-p "GET / " request)
           (cl-incf roots)
           (hermes-test--bootstrap-reply peer "fresh-token"))
          (t
           (cl-incf writes)
           (hermes-test--http-reply
            peer (if (string-match-p "X-Hermes-Session-Token: fresh-token" request) 200 401)
            "{\"ok\":true}"))))
       (lambda (base)
         (let ((client (make-hermes-dashboard-transport-client
                        :base-url base :token "old-token"
                        :credential-kind 'discovered-token)))
           (cl-letf (((symbol-function 'auth-source-search) (lambda (&rest _) nil)))
             (let ((promise (hermes-dashboard-transport-api-request-async
                             method "/api/profiles" :client client)))
               (hermes-test--http-wait
                (lambda () (not (eq (hermes--promise-state promise) 'pending))))
               (should (eq (hermes--promise-state promise)
                           (if (equal method "GET") 'resolved 'rejected)))
               (should (= writes (if (equal method "GET") 2 1)))
               (should (= roots (if (equal method "GET") 1 0)))
               (should-not (hermes-dashboard-transport-client-token client))))))))))

(ert-deftest hermes-transport-discovery-reconnect ()
  "Manual and automatic reconnect rediscover the rotated token."
  (dolist (automatic '(nil t))
    (let ((process-environment nil)
        (url-proxy-services nil)
        (hermes-dashboard-transport-ready-timeout nil)
        (hermes-dashboard-transport-reconnect-base-delay 0.01)
        (hermes-dashboard-transport--clients (make-hash-table :test #'equal))
        (roots 0) opened client)
    (hermes-test--with-http-server
     (lambda (peer request)
       (if (string-prefix-p "GET /api/status " request)
           (hermes-test--http-reply peer 200 "{\"auth_required\":false}")
         (hermes-test--bootstrap-reply
          peer (format "token-%s" (cl-incf roots)))))
     (lambda (base)
       (let ((hermes-dashboard-transport-websocket-open-function
              (lambda (url _client) (push url opened) nil)))
         (cl-letf (((symbol-function 'auth-source-search) (lambda (&rest _) nil)))
           (unwind-protect
               (progn
                 (setq client (hermes-dashboard-transport-acquire
                               :start-mode 'remote :remote-url base))
                 (hermes-test--http-wait (lambda () opened))
                 (should (eq (hermes-dashboard-transport-client-credential-kind client)
                             'discovered-token))
                 (should-not (hermes-dashboard-transport-client-credential-reusable-p client))
                 (if automatic
                     (progn
                       (setf (hermes-dashboard-transport-client-ready-p client) t)
                       (hermes-dashboard-transport--handle-socket-down client "Fixture restart"))
                   (hermes-dashboard-transport-reconnect client))
                 (hermes-test--http-wait (lambda () (= (length opened) 2)))
                 (should (= roots 2))
                 (should (string-suffix-p "?token=token-2" (car opened)))
                 (should (string-suffix-p "?token=token-1" (cadr opened))))
             (when client (hermes-dashboard-transport-stop client))))))))))

(ert-deftest hermes-transport-discovery-no-unsafe-destinations ()
  "Missing credentials never trigger HTTP discovery on nonliteral hosts."
  (let ((process-environment nil) requests)
    (cl-letf (((symbol-function 'auth-source-search) (lambda (&rest _) nil)))
      (let ((hermes-dashboard-transport-http-request-async-function
             (lambda (&rest args) (push args requests) (hermes--promise-resolved nil))))
        (dolist (base '("http://example.test" "http://localhost" "http://127.1"
                        "http://2130706433" "http://127.0.0.1.example.test" "http://[::1]"
                        "http://127.0.0.1@evil.test" "http://[::ffff:127.0.0.1]"
                        "http://127.0.0.1?x" "http://127.0.0.1/#fragment"))
          (should (eq (hermes--promise-state
                       (hermes-dashboard-transport--remote-token-auth-async
                        nil nil base)) 'rejected)))
        (should-not requests)))))

(ert-deftest hermes-transport-discovery-explicit-precedence ()
  "Argument, auth-source, and environment tokens never trigger discovery."
  (dolist (source '(argument auth-source environment))
    (let ((process-environment (list "HERMES_DASHBOARD_SESSION_TOKEN=env-token"))
          requests)
      (cl-letf (((symbol-function 'auth-source-search)
                 (lambda (&rest _) (unless (eq source 'environment)
                                    (list (list :secret "stored-token"))))))
        (let* ((hermes-dashboard-transport-http-request-async-function
                (lambda (&rest args) (push args requests) (hermes--promise-resolved nil)))
               (promise (hermes-dashboard-transport--remote-token-auth-async
                         nil nil "http://127.0.0.1:9119"
                         (and (eq source 'argument) "argument-token"))))
          (should (eq (hermes--promise-state promise) 'resolved))
          (should (equal (plist-get (hermes--promise-value promise) :token)
                         (pcase source ('argument "argument-token")
                                ('auth-source "stored-token") (_ "env-token"))))
          (should (eq (plist-get (hermes--promise-value promise) :kind) 'legacy-token))
          (should-not requests))))))

(ert-deftest hermes-transport-discovery-redirects-and-malformed ()
  "Reject root/status redirects and malformed HTML without following or echoes."
  (dolist (case '(redirect status-redirect status-error missing gated duplicate malformed))
    (let ((process-environment nil) (url-proxy-services nil)
          requests promise)
      (hermes-test--with-http-server
       (lambda (peer request)
         (push request requests)
         (cond
          ((and (eq case 'status-redirect) (string-prefix-p "GET /api/status " request))
           (hermes-test--bootstrap-reply peer "hidden-secret" 302 "Location: /stolen\r\n"))
          ((and (eq case 'status-error) (string-prefix-p "GET /api/status " request))
           (hermes-test--bootstrap-reply peer "hidden-secret" 500))
          (t
           (hermes-test--bootstrap-reply
            peer "hidden-secret" (if (eq case 'redirect) 302 200)
            (and (eq case 'redirect) "Location: /stolen\r\n")
            (pcase case
              ('missing "<html>hidden-secret</html>")
              ('gated "<script>window.__HERMES_SESSION_TOKEN__=\"hidden-secret\";window.__HERMES_AUTH_REQUIRED__=true;</script>")
              ('duplicate "window.__HERMES_SESSION_TOKEN__=\"hidden-secret\";window.__HERMES_SESSION_TOKEN__=\"other\";window.__HERMES_AUTH_REQUIRED__=false;")
              ('malformed "window.__HERMES_SESSION_TOKEN__=\"hidden-secret\\q\";window.__HERMES_AUTH_REQUIRED__=false;"))))))
       (lambda (base)
         (cl-letf (((symbol-function 'auth-source-search) (lambda (&rest _) nil)))
           (setq promise
                 (hermes-dashboard-transport--remote-auth-async
                  nil nil base (if (memq case '(status-redirect status-error)) 'auto 'token)))
           (hermes-test--http-wait
            (lambda () (not (eq (hermes--promise-state promise) 'pending))))
           (should (eq (hermes--promise-state promise) 'rejected))
           (should-not (string-match-p "hidden-secret" (format "%S" (hermes--promise-value promise))))
           (should (= (length requests) 1))))))))

(ert-deftest hermes-transport-discovery-gated-no-downgrade ()
  "Auto, basic, and native failures never fall back to the HTML token."
  (dolist (method '(auto basic native))
    (let ((process-environment nil) (url-proxy-services nil) requests)
      (hermes-test--with-http-server
       (lambda (peer request)
         (push request requests)
         (hermes-test--http-reply
          peer 200 "{\"auth_required\":true,\"auth_providers\":[\"basic\"]}"))
       (lambda (base)
         (cl-letf (((symbol-function 'auth-source-search) (lambda (&rest _) nil))
                   ((symbol-function 'hermes-dashboard-transport--native-token-load) (lambda (&rest _) nil)))
           (let ((promise (hermes-dashboard-transport--remote-auth-async
                           nil nil base method)))
             (hermes-test--http-wait
              (lambda () (not (eq (hermes--promise-state promise) 'pending))))
             (should (eq (hermes--promise-state promise) 'rejected))
             (should (= (length requests) 1))
             (should (string-prefix-p "GET /api/status " (car requests))))))))))

(ert-deftest hermes-transport-discovery-startup-retirement ()
  "Stop or endpoint replacement retires the pending real HTTP bootstrap."
  (dolist (retirement '(stop endpoint))
    (let ((process-environment nil) (url-proxy-services nil)
          (hermes-dashboard-transport-ready-timeout nil)
          peer opened client)
      (hermes-test--with-http-server
       (lambda (connection _request) (setq peer connection))
       (lambda (base)
         (let ((hermes-dashboard-transport-websocket-open-function
                (lambda (&rest _) (setq opened t) nil)))
           (cl-letf (((symbol-function 'auth-source-search) (lambda (&rest _) nil)))
             (unwind-protect
                 (progn
                   (setq client (hermes-dashboard-transport-start
                                 :start-mode 'remote :remote-url base
                                 :remote-auth-method 'token))
                   (hermes-test--http-wait (lambda () peer))
                   (should (functionp (hermes-dashboard-transport-client-startup-cancel client)))
                   (if (eq retirement 'stop)
                       (hermes-dashboard-transport-stop client)
                     (setf (hermes-dashboard-transport-client-base-url client) "http://127.0.0.1:1"))
                   (when (process-live-p peer)
                     (hermes-test--bootstrap-reply peer "retired-token"))
                   (hermes-test--http-wait
                    (lambda () (not (hermes-dashboard-transport-client-startup-cancel client))))
                   (should-not opened)
                   (should-not (hermes-dashboard-transport-client-token client)))
               (when client (hermes-dashboard-transport-stop client))))))))))

(ert-deftest hermes-transport-discovery-rest-retired-owner ()
  "A retired REST reader cannot publish the late credential or dispatch."
  (let ((process-environment nil) (url-proxy-services nil)
        (hermes-dashboard-transport-remote-auth-method 'token)
        (hermes-dashboard-transport--api-auth nil)
        (current t) peer requests)
    (hermes-test--with-http-server
     (lambda (connection request) (setq peer connection) (push request requests))
     (lambda (base)
       (let ((hermes-dashboard-transport-url base))
         (cl-letf (((symbol-function 'auth-source-search) (lambda (&rest _) nil)))
           (let ((promise (hermes-dashboard-transport-api-request-async
                           "POST" "/mutation" :current-p (lambda () current))))
             (hermes-test--http-wait (lambda () peer))
             (setq current nil)
             (hermes-test--bootstrap-reply peer "retired-token")
             (hermes-test--http-wait
              (lambda () (not (eq (hermes--promise-state promise) 'pending))))
             (should (eq (hermes--promise-state promise) 'rejected))
             (should (= (length requests) 1))
             (should-not hermes-dashboard-transport--api-auth))))))))

(ert-deftest hermes-transport-discovery-rest-endpoint-scope ()
  "REST cache changes endpoints without forwarding the other endpoint's token."
  (let ((process-environment nil) (url-proxy-services nil)
        (hermes-dashboard-transport--api-auth nil)
        (hermes-dashboard-transport-remote-auth-method 'token)
        requests)
    (cl-labels ((handler (token peer request)
                  (push (cons token request) requests)
                  (if (string-prefix-p "GET / " request)
                      (hermes-test--bootstrap-reply peer token)
                    (hermes-test--http-reply peer 200 "{\"ok\":true}"))))
      (hermes-test--with-http-server
       (lambda (peer request) (handler "token-a" peer request))
       (lambda (a)
         (hermes-test--with-http-server
          (lambda (peer request) (handler "token-b" peer request))
          (lambda (b)
            (cl-letf (((symbol-function 'auth-source-search) (lambda (&rest _) nil)))
              (dolist (base (list a b a))
                (let* ((hermes-dashboard-transport-url base)
                       (promise (hermes-dashboard-transport-api-request-async "GET" "/api/profiles")))
                  (hermes-test--http-wait
                   (lambda () (not (eq (hermes--promise-state promise) 'pending))))
                  (should (eq (hermes--promise-state promise) 'resolved))))))))))
    (should (= (length requests) 6))
    (dolist (entry requests)
      (unless (string-prefix-p "GET / " (cdr entry))
        (should (string-match-p
                 (concat "X-Hermes-Session-Token: " (car entry) "\r\n") (cdr entry)))))))

(ert-deftest hermes-transport-discovery-proxy-and-timeout ()
  "Bootstrap bypasses proxies; an unanswered request releases its owner."
  (let ((process-environment nil) proxy-requests)
    (hermes-test--with-http-server
     (lambda (peer request)
       (push request proxy-requests)
       (hermes-test--bootstrap-reply peer "proxy-token"))
     (lambda (proxy)
       (dolist (respond '(t nil))
         (let ((url-proxy-services `(("http" . ,(substring proxy 7))))
               (owner (make-hermes-dashboard-transport-client))
               (hermes-dashboard-transport-http-timeout 0.05))
           (hermes-test--with-http-server
            (lambda (peer _request)
              (when respond (hermes-test--bootstrap-reply peer "direct-token")))
            (lambda (base)
              (cl-letf (((symbol-function 'auth-source-search) (lambda (&rest _) nil)))
                (let ((promise
                       (hermes-dashboard-transport--remote-token-auth-async
                        nil nil base nil
                        (lambda (expected next)
                          (hermes-dashboard-transport--startup-cancel-setter owner expected next)))))
                  (hermes-test--http-wait
                   (lambda () (not (eq (hermes--promise-state promise) 'pending))))
                  (should (eq (hermes--promise-state promise) (if respond 'resolved 'rejected)))
                  (when respond
                    (should (equal (plist-get (hermes--promise-value promise) :token) "direct-token")))
                  (should-not (hermes-dashboard-transport-client-startup-cancel owner))))))))))
    (should-not proxy-requests)))

(ert-deftest hermes-transport-discovery-rest-client-retirement ()
  "A tokenless discovered client still fences authentication after retirement."
  (let ((process-environment nil) (url-proxy-services nil)
        (hermes-dashboard-transport-remote-auth-method 'token)
        (hermes-dashboard-transport--api-auth nil)
        peer requests)
    (hermes-test--with-http-server
     (lambda (connection request) (setq peer connection) (push request requests))
     (lambda (base)
       (let ((client (make-hermes-dashboard-transport-client
                      :base-url base :credential-kind 'discovered-token)))
         (cl-letf (((symbol-function 'auth-source-search) (lambda (&rest _) nil)))
           (let ((promise (hermes-dashboard-transport-api-request-async
                           "GET" "/api/profiles" :client client)))
             (hermes-test--http-wait (lambda () peer))
             (hermes-dashboard-transport-stop client)
             (hermes-test--bootstrap-reply peer "retired-token")
             (hermes-test--http-wait
              (lambda () (not (eq (hermes--promise-state promise) 'pending))))
             (should (eq (hermes--promise-state promise) 'rejected))
             (should (= (length requests) 1))
             (should-not hermes-dashboard-transport--api-auth))))))))

(ert-deftest hermes-transport-discovery-rest-no-recovery-for-other-owners ()
  "403, explicit tokens, and stale 401 callbacks never bootstrap or clear successors."
  (dolist (case '(forbidden explicit successor))
    (let ((url-proxy-services nil) peer requests)
      (hermes-test--with-http-server
       (lambda (connection request) (setq peer connection) (push request requests))
       (lambda (base)
         (let* ((client (make-hermes-dashboard-transport-client
                         :base-url base :token "original-token"
                         :credential-kind (if (eq case 'explicit) 'legacy-token 'discovered-token)))
                (promise (hermes-dashboard-transport-api-request-async "GET" "/api/profiles" :client client)))
           (hermes-test--http-wait (lambda () peer))
           (when (eq case 'successor)
             (setf (hermes-dashboard-transport-client-token client) "successor-token"))
           (hermes-test--http-reply peer (if (eq case 'forbidden) 403 401)
                                    "{\"detail\":\"original-token denied\"}")
           (hermes-test--http-wait
            (lambda () (not (eq (hermes--promise-state promise) 'pending))))
           (should (eq (hermes--promise-state promise) 'rejected))
           (should-not (string-match-p "original-token" (hermes--promise-value promise)))
           (should (equal (hermes-dashboard-transport-client-token client)
                          (if (eq case 'successor) "successor-token" "original-token")))
           (should (= (length requests) 1))))))))

(defun hermes-test--http-explicit-auth ()
  "Exercise explicit-only asynchronous authentication using real HTTP."
  (dolist (challenge '(nil "WWW-Authenticate: Basic realm=\"fixture\"\r\n"))
    (dolist (authorization '(nil "Basic Zml4dHVyZTpwYXNz" "Bearer fixture-token"))
      (dolist (cached '(nil t))
        (let ((url-proxy-services nil)
              (url-http-real-basic-auth-storage nil)
              (url-http-proxy-basic-auth-storage nil)
              prompts ambient requests)
          (hermes-test--with-http-server
           (lambda (peer request)
             (push request requests)
             (hermes-test--http-reply
              peer (if authorization 200 401)
              (if authorization "{\"ok\":true}" "{\"detail\":\"denied fixture-secret\"}")
              challenge))
           (lambda (base)
             (when cached
               (setq url-http-real-basic-auth-storage
                     (list (list (substring base 7)
                                 '("/" . "YW1iaWVudDpwYXNz")))))
             (cl-letf (((symbol-function 'read-string)
                        (lambda (&rest _) (push 'username prompts) "fixture"))
                       ((symbol-function 'read-passwd)
                        (lambda (&rest _) (push 'password prompts) "pass"))
                       ((symbol-function 'url-do-auth-source-search)
                        (lambda (&rest _) (push 'lookup ambient) nil)))
               (let* ((args (list (concat base "/mutation") :method "POST"
                                  :data "{}" :secrets '("fixture-secret")
                                  ;; HTTP names are case-insensitive even though
                                  ;; url.el's explicit-auth checks are not.
                                  :headers (and authorization
                                                (list (cons "authorization" authorization)))))
                      (result
                       (let* ((owner (make-hermes-dashboard-transport-client))
                              (settlements 0)
                              (promise
                               (apply #'hermes-dashboard-transport--default-http-request-async
                                      (append args
                                              (list :cancel-setter
                                                    (lambda (expected next)
                                                      (hermes-dashboard-transport--startup-cancel-setter
                                                       owner expected next)))))))
                         (hermes--promise-then
                          promise (lambda (_) (cl-incf settlements))
                          (lambda (_) (cl-incf settlements)))
                         (hermes-test--http-wait
                          (lambda () (not (eq (hermes--promise-state promise) 'pending))))
                         (should (= settlements 1))
                         (should-not (hermes-dashboard-transport-client-startup-cancel owner))
                         (hermes--promise-value promise))))
                 (should-not prompts)
                 (should-not ambient)
                 (should (= (length requests) 1))
                 (should-not (string-match-p "YW1iaWVudDpwYXNz" (car requests)))
                 (if authorization
                     (progn
                       (should (= (plist-get result :status) 200))
                       (should (equal (plist-get result :body) '((ok . t))))
                       (should (string-match-p
                                (regexp-quote (concat "Authorization: " authorization "\r\n"))
                                (car requests))))
                   (should (eq (car result) 'hermes-dashboard-http-error))
                   (should (= (nth 2 result) 401))
                   (should-not (string-match-p "fixture-secret" (cadr result)))))))))))))

(ert-deftest hermes-transport-http-explicit-auth-async ()
  "Async HTTP preserves explicit Basic/bearer and sanitized numeric status."
  (hermes-test--http-explicit-auth))

(ert-deftest hermes-transport-http-native-acquire-explicit-sign-in ()
  "Public native acquisition settles rejected refresh under its exact owner."
  (dolist (challenge '(nil "WWW-Authenticate: Basic realm=\"fixture\"\r\n"))
    (dolist (mode '(rejected stopped successor success))
      (let ((url-proxy-services nil)
            (url-http-real-basic-auth-storage nil)
            (url-http-proxy-basic-auth-storage nil)
            (hermes-dashboard-transport--clients (make-hash-table :test #'equal))
            (hermes-dashboard-transport--native-token-memory (make-hash-table :test #'equal))
            (hermes-dashboard-transport--native-refreshes (make-hash-table :test #'equal))
            (hermes-dashboard-transport-ready-timeout nil)
            (hermes-dashboard-transport-heartbeat-interval nil)
            (stored (list :access-token "old" :refresh-token "old-refresh" :expires-at 0))
            client refresh-peer requests events opened prompts ambient
            (logins 0) (stores 0) (rejections 0))
        (hermes-test--with-http-server
         (lambda (peer request)
           (push request requests)
           (cond
            ((string-prefix-p "GET /api/status " request)
             (hermes-test--http-reply peer 200
                                      "{\"auth_required\":true,\"auth_flows\":[\"native_pkce\"]}"))
            ((string-prefix-p "POST /auth/native/refresh " request)
             (setq refresh-peer peer))
            (t
             (should (string-prefix-p "POST /api/auth/ws-ticket " request))
             (should (string-match-p "Authorization: Bearer rotated\r\n" request))
             (hermes-test--http-reply peer 200 "{\"ticket\":\"fixture-ticket\"}"))))
         (lambda (base)
           (puthash base stored hermes-dashboard-transport--native-token-memory)
           (cl-letf (((symbol-function 'hermes-dashboard-transport--native-token-load-disk)
                      (lambda (_) stored))
                     ((symbol-function 'hermes-dashboard-transport--native-token-write-disk)
                      (lambda (_ tokens) (cl-incf stores) (setq stored tokens) t))
                     ((symbol-function 'hermes-dashboard-transport--native-login-async)
                      (lambda (&rest _) (cl-incf logins)
                        (hermes--promise-rejected "Explicit sign-in cancelled")))
                     ((symbol-function 'hermes-dashboard-transport--open-owned-websocket)
                      (lambda (_ url _) (push url opened)))
                     ((symbol-function 'read-string)
                      (lambda (&rest _) (push 'username prompts) "fixture"))
                     ((symbol-function 'read-passwd)
                      (lambda (&rest _) (push 'password prompts) "pass"))
                     ((symbol-function 'url-do-auth-source-search)
                      (lambda (&rest _) (push 'lookup ambient) nil)))
             (unwind-protect
                 (progn
                   (setq client
                         (hermes-dashboard-transport-acquire
                          :start-mode 'remote :remote-url base :remote-auth-method 'native
                          :callback (lambda (event) (push event events))))
                   (hermes--promise-catch
                    (hermes-dashboard-transport-client-ready-promise client)
                    (lambda (_) (cl-incf rejections)))
                   (hermes-test--http-wait (lambda () refresh-peer))
                   (pcase mode
                     ('stopped (hermes-dashboard-transport-stop client "Retired fixture"))
                     ('successor
                      (setq stored (list :access-token "newer" :refresh-token "newer-refresh"
                                         :expires-at 4102444800))
                      (puthash base stored hermes-dashboard-transport--native-token-memory)))
                   (hermes-test--http-reply
                    refresh-peer (if (eq mode 'success) 200 401)
                    (if (eq mode 'success)
                        "{\"access_token\":\"rotated\",\"refresh_token\":\"rotated-refresh\",\"expires_at\":4102444800}"
                      "{\"detail\":\"rejected old-refresh\"}") challenge)
                   (hermes-test--http-wait
                    (lambda ()
                      (or prompts
                          (if (eq mode 'success) opened
                            (eq 'rejected
                                (hermes--promise-state
                                 (hermes-dashboard-transport-client-ready-promise client)))))))
                   (should-not prompts)
                   (should-not ambient)
                   (should (= logins (if (eq mode 'rejected) 1 0)))
                   (should (= stores (if (eq mode 'success) 1 0)))
                   (should (= rejections (if (eq mode 'success) 0 1)))
                   (should (= (length requests) (if (eq mode 'success) 3 2)))
                   (should-not (hermes-dashboard-transport-client-startup-cancel client))
                   (should (zerop (hash-table-count hermes-dashboard-transport--native-refreshes)))
                   (when (eq mode 'successor)
                     (should (equal (plist-get stored :access-token) "newer")))
                   (unless (eq mode 'success) (should-not opened))
                   (should-not (string-match-p "old-refresh" (prin1-to-string events))))
               (when client (hermes-dashboard-transport-stop client "Fixture cleanup"))))))))))

(ert-deftest hermes-transport-http-policy-leaves-other-url-clients-alone ()
  "Ordinary url.el users retain their ambient authentication behavior."
  (let ((url-proxy-services nil)
        (url-http-real-basic-auth-storage nil)
        (url-request-extra-headers nil)
        request)
    (hermes-test--with-http-server
     (lambda (peer text)
       (setq request text)
       (hermes-test--http-reply peer 200 "{}"))
     (lambda (base)
       (setq url-http-real-basic-auth-storage
             (list (list (substring base 7) '("/" . "YW1iaWVudDpwYXNz"))))
       (let ((buffer (url-retrieve-synchronously base t t 3)))
         (unwind-protect
             (progn
               (should (buffer-live-p buffer))
               (should (string-match-p "Authorization: Basic YW1iaWVudDpwYXNz\r\n" request)))
           (when (buffer-live-p buffer) (kill-buffer buffer))))))))

(ert-deftest hermes-transport-http-basic-acquire-success ()
  "Explicit dashboard password login still reaches the ticket endpoint."
  (let ((url-proxy-services nil)
        (url-http-real-basic-auth-storage nil)
        (hermes-dashboard-transport--clients (make-hash-table :test #'equal))
        (hermes-dashboard-transport-ready-timeout nil)
        (hermes-dashboard-transport-heartbeat-interval nil)
        (credential-reads 0) requests opened client)
    (hermes-test--with-http-server
     (lambda (peer request)
       (push request requests)
       (cond
        ((string-prefix-p "GET /api/status " request)
         (hermes-test--http-reply peer 200
                                  "{\"auth_required\":true,\"auth_providers\":[\"basic\"]}"))
        ((string-prefix-p "POST /auth/password-login " request)
         (should (string-match-p "\"username\":\"fixture\"" request))
         (should (string-match-p "\"password\":\"fixture-password\"" request))
         (hermes-test--http-reply peer 200 "{}" "Set-Cookie: session=fixture-cookie\r\n"))
        (t
         (should (string-prefix-p "POST /api/auth/ws-ticket " request))
         (should (string-match-p "Cookie: session=fixture-cookie\r\n" request))
         (hermes-test--http-reply peer 200 "{\"ticket\":\"fixture-ticket\"}"))))
     (lambda (base)
       (cl-letf (((symbol-function 'hermes-dashboard-transport--remote-basic-credentials)
                  (lambda (_) (cl-incf credential-reads)
                    '(:username "fixture" :password "fixture-password")))
                 ((symbol-function 'hermes-dashboard-transport--open-owned-websocket)
                  (lambda (_ url _) (push url opened))))
         (unwind-protect
             (progn
               (setq client (hermes-dashboard-transport-acquire
                             :start-mode 'remote :remote-url base :remote-auth-method 'basic))
               (hermes-test--http-wait (lambda () opened))
               (should (= credential-reads 1))
               (should (= (length requests) 3))
               (should (string-suffix-p "ticket=fixture-ticket" (car opened)))
               (should-not (hermes-dashboard-transport-client-startup-cancel client)))
           (when client (hermes-dashboard-transport-stop client "Fixture cleanup"))))))))

(ert-deftest hermes-transport-file-bytes-canonical-envelope ()
  "Decode canonical envelopes without interpreting their bytes as text."
  (dolist (wire '("{\"size\":0,\"data_url\":\"data:application/octet-stream;base64,\"}"
                  "{\"size\":3,\"data_url\":\"data:application/octet-stream;base64,AP9B\"}"))
    (let ((expected (if (string-match-p "AP9B" wire) (unibyte-string 0 255 65) "")))
      (dolist (object-type '(alist plist hash-table))
        (let* ((result (json-parse-string wire :object-type object-type))
               (bytes (hermes-transport-file-bytes result 3)))
          (should (equal bytes expected))
          (should-not (multibyte-string-p bytes)))))))

(ert-deftest hermes-transport-file-bytes-rejects-invalid-envelope ()
  "Reject bad sizes, URL shapes, payloads, padding and nonzero pad bits."
  (dolist (size '(nil t :false -1 1.0 "1" 4))
    (should-error (hermes-transport-file-bytes
                   (list :size size :data_url "data:x;base64,eA==") 3)))
  (dolist (url '(nil 42 "file:/remote/log" "data:x,eA=="
                 "data:x;utf-8;base64,eA==" "data:x\n;base64,eA=="
                 "data:x;base64,eA" "data:x;base64,eA==="
                 "data:x;base64,e@==" "data:x;base64,eA==\n"
                 "data:x;base64,e A==" "data:x;base64,eB=="
                 "data:x;base64,eA==trailing" "data:x;base64,eHg="))
    (should-error (hermes-transport-file-bytes (list :size 1 :data_url url) 3))))

(ert-deftest hermes-transport-file-bytes-bounds-before-decoding ()
  "Reject declared oversize and oversized URL allocations before decoding."
  (let ((calls 0))
    (cl-letf (((symbol-function 'base64-decode-string)
               (lambda (&rest _) (cl-incf calls) "")))
      (dolist (result (list '(:size 4 :data_url "data:x;base64,")
                           (list :size 0 :data_url
                                 (concat "data:" (make-string 1024 ?x) ";base64,"))
                           (list :size 0 :data_url
                                 (concat "data:x;base64," (make-string 1024 ?A)))))
        (should-error (hermes-transport-file-bytes result 3)))
      (should (zerop calls)))))

(ert-deftest hermes-transport-work-process-exit-types ()
  "Exited processes are done unless a reason or nonzero integer says otherwise."
  (dolist (case '(("\"exit_code\":0" done) ("\"exit_code\":7" failed)
                  ("\"exit_code\":null" done) ("\"exit_code\":\"7\"" done)
                  ("\"exit_code\":0,\"completion_reason\":\"killed\"" killed)
                  ("\"exit_code\":0,\"completion_reason\":\"lost\"" lost)
                  ("\"completion_reason\":\"failed_start\"" failed)))
    (let ((row (car (hermes-transport-work-processes
                     (hermes-transport-json-parse-lossless
                      (format "{\"processes\":[{\"session_id\":\"p\",\"status\":\"exited\",%s}]}"
                              (car case)))))))
      (should (eq (plist-get row :state) (cadr case)))
      (should (equal (plist-get row :key) '(process . "p")))
      (should (equal (plist-get row :status) "exited"))))
  (should (eq (hermes-transport-work-process-state "future" nil nil) 'running)))

(ert-deftest hermes-transport-work-process-metadata ()
  "Malformed rows fail the read; elapsed comes from uptime, not local ISO time."
  (dolist (bad '("null" "false" "7" "{}" "{\"session_id\":\"\"}" "{\"session_id\":3}"))
    (should-error (hermes-transport-work-processes
                   (hermes-transport-json-parse-lossless
                    (format "{\"processes\":[{\"session_id\":\"ok\"},%s]}" bad)))))
  (let* ((rows (hermes-transport-work-processes
                (hermes-transport-json-parse-lossless
                 "{\"processes\":[{\"session_id\":\"dup\",\"status\":\"running\"},{\"session_id\":\"dup\"},{\"session_id\":\"live\",\"status\":\"running\",\"command\":{},\"cwd\":false,\"started_at\":\"2026-10-12T10:00:00\",\"uptime_seconds\":42,\"output_preview\":\"first\\nlast line\\n\\n\"},{\"session_id\":\"gone\",\"status\":\"exited\",\"exit_code\":3,\"exited_at\":1700000000.5,\"completion_reason\":\"exited\"}]}")))
         (live (seq-find (lambda (row) (equal (plist-get row :id) "live")) rows))
         (gone (seq-find (lambda (row) (equal (plist-get row :id) "gone")) rows)))
    (should (equal (mapcar (lambda (row) (plist-get row :id)) rows) '("dup" "live" "gone")))
    (should (eq (plist-get live :state) 'running))
    (should (equal (plist-get live :command) "—"))
    (should (equal (plist-get live :cwd) "—"))
    (should (= (plist-get live :uptime) 42))
    (should (equal (plist-get live :last-line) "last line"))
    (should (= (plist-get gone :exited-at) 1700000000.5))
    (should (= (plist-get gone :exit-code) 3))
    (should (equal (plist-get gone :reason) "exited"))))

(ert-deftest hermes-transport-work-subagent-rows ()
  "Only a real array is a roster; rows keep the backend's tree metadata."
  (dolist (wire '("{}" "{\"subagents\":null}" "{\"subagents\":false}"
                  "{\"subagents\":{}}" "{\"subagents\":0}" "[]"))
    (should-error (hermes-transport-work-subagents
                   (hermes-transport-json-parse-lossless wire))))
  (should-not (hermes-transport-work-subagents
               (hermes-transport-json-parse-lossless "{\"subagents\":[]}")))
  ;; One malformed entry fails the whole read rather than shrinking it.
  (dolist (bad '("null" "false" "{}" "7" "{\"subagent_id\":\"\"}"))
    (should-error (hermes-transport-work-subagents
                   (hermes-transport-json-parse-lossless
                    (format "{\"subagents\":[{\"subagent_id\":\"a\"},%s]}" bad)))))
  (let ((row (car (hermes-transport-work-subagents
                   (hermes-transport-json-parse-lossless
                    "{\"subagents\":[{\"subagent_id\":\"c\",\"parent_id\":\"p\",\"depth\":1,\"delegation_id\":\"d\",\"goal\":\"G\",\"model\":\"m\",\"started_at\":12.5,\"status\":\"queued\",\"tool_count\":3,\"last_tool\":\"terminal\",\"accepting_steer\":true},{\"subagent_id\":\"c\",\"status\":\"running\"}]}")))))
    (should (equal row '(:key (delegate . "c") :id "c" :kind delegate
                              :status "queued" :state queued :parent "p" :depth 1
                              :delegation-id "d" :goal "G" :model "m" :started 12.5
                              :tool-count 3 :last-tool "terminal" :accepting-steer t)))))

(ert-deftest hermes-transport-w0-lossless-json-types ()
  "Lossless parsing preserves every JSON type without altering legacy parsing."
  (let* ((wire "{\"array\":[],\"object\":{},\"null\":null,\"false\":false,\"true\":true,\"number\":0,\"text\":\"\"}")
         (value (hermes-transport-json-parse-lossless wire)))
    (should (hash-table-p value))
    (should (equal (gethash "array" value) []))
    (should (hash-table-p (gethash "object" value)))
    (should (= 0 (hash-table-count (gethash "object" value))))
    (should (eq (gethash "null" value) :json-null))
    (should (eq (gethash "false" value) :json-false))
    (should (eq (gethash "true" value) t))
    (should (= (gethash "number" value) 0))
    (should (equal (gethash "text" value) ""))
    (should (eq (gethash "absent" value :missing) :missing))
    (should (equal (hermes-transport-json-parse wire)
                   '((array) (object) (null) (false) (true . t)
                     (number . 0) (text . ""))))))

(ert-deftest hermes-transport-dashboard-shows-review-summary ()
  "`review.summary' becomes a status event carrying its text, not an Unknown event."
  (let (events)
    (let ((client (make-hermes-dashboard-transport-client
                   :callback (lambda (event) (push event events)))))
      (hermes-dashboard-transport--handle-frame
       client (hermes-dashboard-transport--encode-frame
               '((jsonrpc . "2.0")
                 (method . "event")
                 (params . ((type . "review.summary")
                            (session_id . "sid")
                            (payload . ((text . "Self-improvement review: profile updated")))))))))
    (let ((event (car events)))
      (should event)
      (should (eq (plist-get event :type) 'status))
      (should (equal (plist-get event :content)
                     "Self-improvement review: profile updated")))))

(ert-deftest hermes-dashboard-rpc-session-requests-identify-client-surface ()
  "Session create and resume requests identify the terminal client surface."
  (let (requests)
    (cl-letf (((symbol-function 'hermes-dashboard-transport-request)
               (lambda (_client method params &rest _)
                 (push (cons method params) requests))))
      (hermes-dashboard-transport-session-create 'client)
      (hermes-dashboard-transport-session-resume 'client "stored"))
    (should
     (equal (nreverse requests)
            '(("session.create" (source . "tui"))
              ("session.resume" (session_id . "stored")
               (source . "tui")))))))

(ert-deftest hermes-dashboard-rpc-clarify-question-sends-question-id ()
  "A batched clarification answer identifies its question as a JSON array."
  (let (request)
    (cl-letf (((symbol-function 'hermes-dashboard-transport-request)
               (lambda (_client method params &rest _)
                 (setq request (cons method params)))))
      (hermes-dashboard-transport-clarify-question-respond
       'client "request" "q1" '("one" "two")))
    (should
     (equal request
            '("clarify.respond" (request_id . "request")
              (question_id . "q1") (answer . ["one" "two"]))))))

(ert-deftest hermes-dashboard-rpc-clarify-multiselect-serializes-before-send ()
  "Multi-select answers serialize as arrays, including an empty selection."
  (let ((client (make-hermes-dashboard-transport-client
                 :websocket 'fake-websocket
                 :pending (make-hash-table :test #'equal)))
        frames)
    (let ((hermes-dashboard-transport-request-timeout nil)
          (hermes-dashboard-transport-websocket-send-function
           (lambda (_websocket frame) (push frame frames))))
      (hermes-dashboard-transport-clarify-question-respond
       client "request" "q1" '("one" "two"))
      (hermes-dashboard-transport-clarify-question-respond
       client "request" "q2" '(nil)))
    (should (string-match-p
             (regexp-quote "\"answer\":[\"one\",\"two\"]")
             (cadr frames)))
    (should (string-match-p
             (regexp-quote "\"answer\":[]")
             (car frames)))))

(ert-deftest hermes-dashboard-rpc-session-create-sends-runtime-choices ()
  "Session creation serializes customized model, provider, reasoning, and tier."
  (let (request)
    (cl-letf (((symbol-function 'hermes-dashboard-transport-request)
               (lambda (_client method params &rest _)
                 (setq request (cons method params)))))
      (hermes-dashboard-transport-session-create
       'client :model "grok-4.6" :provider "xai-oauth"
       :reasoning-effort "high" :fast t))
    (should
     (equal request
            '("session.create" (model . "grok-4.6")
              (provider . "xai-oauth") (reasoning_effort . "high")
              (fast . t) (source . "tui"))))))

(ert-deftest hermes-dashboard-rpc-session-cwd-set-sends-session-and-directory ()
  "Changing a session directory sends its live session id and cwd."
  (let (request)
    (cl-letf (((symbol-function 'hermes-dashboard-transport-request)
               (lambda (_client method params &rest _)
                 (setq request (cons method params)))))
      (hermes-dashboard-transport-session-cwd-set
       'client "/tmp/project" :session-id "sid"))
    (should
     (equal request
            '("session.cwd.set" (session_id . "sid")
              (cwd . "/tmp/project"))))))

(ert-deftest hermes-dashboard-rpc-session-create-omits-unreleased-cwd-explicit ()
  "Keep cwd while dropping an unsupported key through actual JSON encoding."
  (dolist (explicit '(nil t :false))
    (let (request)
      (cl-letf (((symbol-function 'hermes-dashboard-transport-request)
                 (lambda (_client method params &rest _)
                   (setq request
                         (hermes-dashboard-transport--decode-frame
                          (hermes-dashboard-transport--encode-frame
                           `((method . ,method) (params . ,params))))))))
        (hermes-dashboard-transport-session-create
         'client :cwd "/selected" :cwd-explicit explicit :profile "default"))
      (let ((params (hermes-transport--get request 'params)))
        (should (equal (hermes-transport--get request 'method) "session.create"))
        (should (equal (hermes-transport--get params 'cwd) "/selected"))
        (should (equal (hermes-transport--get params 'profile) "default"))
        (should (equal (hermes-transport--get params 'source) "tui"))
        (should-not (hermes-transport--field-present-p params 'cwd_explicit))))))

(ert-deftest hermes-dashboard-rpc-session-compress-sends-session-and-focus ()
  "`session.compress' sends the live session id and optional focus topic."
  (let (requests)
    (cl-letf (((symbol-function 'hermes-dashboard-transport-request)
               (lambda (_client method params &rest _)
                 (push (cons method params) requests))))
      (hermes-dashboard-transport-session-compress 'client :session-id "sid")
      (hermes-dashboard-transport-session-compress
       'client :session-id "sid" :focus-topic "keep blobs"))
    (should
     (equal (nreverse requests)
            '(("session.compress" (session_id . "sid"))
              ("session.compress" (session_id . "sid")
               (focus_topic . "keep blobs")))))))

(ert-deftest hermes-dashboard-rpc-config-set-scopes-live-session ()
  "Config writes preserve the Dashboard session."
  (let (request)
    (cl-letf (((symbol-function 'hermes-dashboard-transport-request)
               (lambda (_client method params &rest _)
                 (setq request (cons method params)))))
      (hermes-dashboard-transport-config-set
       'client "reasoning" "ultra" :session-id "sid"))
    (should
     (equal request
            '("config.set" (key . "reasoning") (value . "ultra")
              (session_id . "sid"))))))

(ert-deftest hermes-transport-dashboard-approval-respond-payload ()
  (let ((client (hermes-test--dashboard-client))
        (hermes-dashboard-transport-request-timeout nil)
        sent-frame)
    (let ((hermes-dashboard-transport-websocket-send-function
           (lambda (_websocket text)
             (setq sent-frame (hermes-dashboard-transport--decode-frame text)))))
      (hermes-dashboard-transport-approval-respond
       client :session-id "sid-approval" :choice "session" :all t))
    (should (equal (alist-get 'method sent-frame) "approval.respond"))
    (should (equal (alist-get 'session_id (alist-get 'params sent-frame))
                   "sid-approval"))
    (should (equal (alist-get 'choice (alist-get 'params sent-frame))
                   "session"))
    (should (eq (alist-get 'all (alist-get 'params sent-frame)) t))))

(ert-deftest hermes-transport-dashboard-terminal-read-respond-payload ()
  (let ((client (hermes-test--dashboard-client))
        (hermes-dashboard-transport-request-timeout nil)
        sent-frame)
    (let ((hermes-dashboard-transport-websocket-send-function
           (lambda (_websocket text)
             (setq sent-frame (hermes-dashboard-transport--decode-frame text)))))
      (hermes-dashboard-transport-terminal-read-respond
       client "req-term" "terminal output line"))
    (should (equal (alist-get 'method sent-frame) "terminal.read.respond"))
    (should (equal (alist-get 'request_id (alist-get 'params sent-frame))
                   "req-term"))
    (should (equal (alist-get 'text (alist-get 'params sent-frame))
                   "terminal output line"))))

(ert-deftest hermes-transport-field-nil-on-absent ()
  (should (equal (hermes-transport--field '((name . "x")) 'name) "x"))
  (should (null (hermes-transport--field '((name . "x")) 'missing)))
  (should (equal (hermes-transport--field '(:name "x") 'name) "x"))
  (let ((h (make-hash-table :test #'equal)))
    (puthash "name" "x" h)
    (should (equal (hermes-transport--field h 'name) "x"))
    (should (null (hermes-transport--field h 'missing)))))

(ert-deftest hermes-transport-display-field-empty-on-absent ()
  (should (equal (hermes-transport--display-field '((name . "x")) 'name) "x"))
  (should (equal (hermes-transport--display-field '((name . "x")) 'missing) ""))
  (should (equal (hermes-transport--display-field nil 'name) "")))

(ert-deftest hermes-transport-non-empty-string ()
  (should (equal (hermes-transport--non-empty-string "x") "x"))
  (should (null (hermes-transport--non-empty-string "")))
  (should (equal (hermes-transport--non-empty-string "  ") "  "))
  (should (null (hermes-transport--non-empty-string nil))))

(ert-deftest hermes-transport-non-blank-string-trims ()
  (should (equal (hermes-transport--non-blank-string "  x  ") "x"))
  (should (null (hermes-transport--non-blank-string "   ")))
  (should (null (hermes-transport--non-blank-string nil))))

(ert-deftest hermes-transport-field-present-detects-nil-value ()
  (should (hermes-transport--field-present-p '((enabled . nil)) 'enabled))
  (should-not (hermes-transport--field-present-p '((enabled . nil)) 'other))
  (should (hermes-transport--field-present-p '(:enabled nil) 'enabled))
  (let ((h (make-hash-table :test #'equal)))
    (puthash "enabled" nil h)
    (should (hermes-transport--field-present-p h 'enabled))
    (should-not (hermes-transport--field-present-p h 'other))))

(ert-deftest hermes-transport-get-matches-key-candidates ()
  (should (equal (hermes-transport--get '(("session_id" . "s")) 'session_id) "s"))
  (should (equal (hermes-transport--get-any '((type . "t")) '(event type)) "t")))

(ert-deftest hermes-transport-send-emits-start-status ()
  (let (events)
    (cl-letf (((symbol-function 'make-process)
               (lambda (&rest _plist) 'fake-process)))
      (should (eq (hermes-transport-send
                   "hello"
                   (lambda (event) (push event events)))
                  'fake-process)))
    (should (equal (nreverse events)
                   '((:type status
                            :event "run.started"
                            :status "running"
                            :content "Starting Hermes"))))))

(ert-deftest hermes-transport-send-cleans-buffer-when-process-start-fails ()
  "A failed CLI process start does not leave its hidden output buffer alive."
  (let (buffer)
    (cl-letf (((symbol-function 'generate-new-buffer)
               (lambda (_name)
                 (setq buffer (get-buffer-create " *hermes-failed-start*"))))
              ((symbol-function 'make-process)
               (lambda (&rest _plist) (error "cannot start"))))
      (should-error (hermes-transport-send "hello" #'ignore))
      (should-not (buffer-live-p buffer)))))

(ert-deftest hermes-transport-send-keeps-cli-stderr-out-of-replies ()
  "The -Q session_id line on stderr never reaches the reply stream.
Reply lines that merely look like metadata survive, and a failure still
reports its stderr diagnostic."
  (skip-unless (executable-find "sh"))
  (let* ((dir (make-temp-file "hermes-cli-stub" t))
         (script (expand-file-name "hermes" dir)))
    (unwind-protect
        (progn
          (with-temp-file script
            (insert "#!/bin/sh\n"
                    "if [ \"$4\" = fail ]; then\n"
                    "  echo 'model unavailable' >&2\n"
                    "  printf '\\nsession_id: 20261011_000000_abcdef\\n' >&2\n"
                    "  exit 3\n"
                    "fi\n"
                    "printf 'hello\\nsession_id: part of the reply\\n'\n"
                    "printf '\\nsession_id: 20261011_000000_abcdef\\n' >&2\n"))
          (set-file-modes script #o755)
          (let ((hermes-command script))
            (dolist (prompt '("ok" "fail"))
              (let (events)
                (hermes-transport-send
                 prompt (lambda (event) (push event events)))
                (with-timeout (10 (ert-fail "CLI transport did not finish"))
                  (while (not (memq (plist-get (car events) :type) '(done error)))
                    (accept-process-output nil 0.05)))
                (let ((reply (mapconcat (lambda (event) (plist-get event :content))
                                        (seq-filter (lambda (event)
                                                      (eq (plist-get event :type) 'delta))
                                                    (reverse events))
                                        "")))
                  (if (equal prompt "ok")
                      (progn
                        (should (eq (plist-get (car events) :type) 'done))
                        (should (equal reply "hello\nsession_id: part of the reply\n")))
                    (should (eq (plist-get (car events) :type) 'error))
                    (should (equal (plist-get (car events) :content)
                                   "model unavailable"))))))))
      (delete-directory dir t))))

;; A stderr pipe kept open by a chatty grandchild must not wedge the sentinel.
(ert-deftest hermes-transport-stderr-drain-is-bounded ()
  "Draining stderr stops even while another process keeps writing to it."
  (skip-unless (executable-find "sh"))
  (let* ((buffer (generate-new-buffer " *hermes-stderr-test*"))
         (pipe (make-pipe-process :name "hermes-stderr-test" :buffer buffer
                                  :noquery t))
         (writer (make-process
                  :name "hermes-stderr-writer" :noquery t
                  :command '("sh" "-c" "while :; do echo x >&2; sleep 0.01; done")
                  :stderr pipe)))
    (unwind-protect
        (let ((start (float-time)))
          (with-timeout (10 (ert-fail "stderr drain did not stop"))
            (should (string-prefix-p "x\n" (hermes-transport--stderr-output buffer))))
          (should (< (- (float-time) start) 5)))
      (delete-process writer)
      (hermes-transport--retire-stderr buffer))))

(ert-deftest hermes-transport-builds-quiet-chat-command ()
  (cl-letf (((symbol-function 'executable-find) #'ignore)
            ((symbol-function 'file-executable-p) #'ignore))
    (let ((hermes-command "hermes"))
      (should (equal (hermes-transport--command "hello")
                     '("hermes" "chat" "-Q" "-q" "hello"))))))

(ert-deftest hermes-transport-dashboard-builds-command ()
  (let* ((hermes-dashboard-transport-command "hermes")
         (env (hermes-dashboard-transport--environment
               "secret-token" '("PATH=/bin")))
         (start-event (hermes-dashboard-transport--start-event
                       "127.0.0.1" 4567 "secret-token")))
    (cl-letf (((symbol-function 'executable-find) #'ignore)
              ((symbol-function 'file-executable-p) #'ignore))
      (should (equal (hermes-dashboard-transport--command "127.0.0.1" 4567)
                     '("hermes" "dashboard" "--no-open" "--tui" "--isolated"
                       "--host" "127.0.0.1" "--port" "4567"))))
    (should (member "PATH=/bin" env))
    (should (member "HERMES_DASHBOARD_SESSION_TOKEN=secret-token" env))
    (should (member "HERMES_DASHBOARD_TUI=1" env))
    (should-not (string-match-p "secret-token" (format "%S" start-event)))
    (should (equal (plist-get start-event :content)
                   "Starting Hermes dashboard on 127.0.0.1:4567"))))

(ert-deftest hermes-transport-dashboard-builds-websocket-url ()
  (should (equal (hermes-dashboard-transport--websocket-url
                  "127.0.0.1" 4567 "secret-token")
                 "ws://127.0.0.1:4567/api/ws?token=secret-token"))
  (should (equal (hermes-dashboard-transport--redacted-websocket-url
                  "127.0.0.1" 4567)
                 "ws://127.0.0.1:4567/api/ws?token=<redacted>")))

(ert-deftest hermes-transport-dashboard-builds-prefixed-remote-urls ()
  (should (equal (hermes-dashboard-transport--api-url
                  "https://dash.example/hermes/" "/api/status")
                 "https://dash.example/hermes/api/status"))
  (should (equal (hermes-dashboard-transport--websocket-url
                  "ignored" nil "ticket-secret"
                  "https://dash.example/hermes/" "ticket")
                 "wss://dash.example/hermes/api/ws?ticket=ticket-secret"))
  (should (equal (hermes-dashboard-transport--redacted-websocket-url
                  "ignored" nil "https://dash.example/hermes/" "ticket")
                 "wss://dash.example/hermes/api/ws?ticket=<redacted>")))

(ert-deftest hermes-transport-dashboard-rejects-remote-url-credentials ()
  (dolist (url '("https://user:password@dash.example/hermes"
                 "https://dash.example/hermes?token=secret-token"
                 "https://dash.example/hermes#secret-fragment"))
    (let ((message (condition-case error
                       (progn
                         (hermes-dashboard-transport--base-url
                          "ignored" nil url)
                         nil)
                     (user-error (error-message-string error)))))
      (should message)
      (should-not (string-match-p "secret-token" message))
      (should-not (string-match-p "secret-fragment" message)))))

(ert-deftest hermes-transport-dashboard-normalize-base-url-empty-is-nil ()
  "Empty or whitespace-only URLs normalize to nil, not \"\"."
  (should-not (hermes-dashboard-transport--normalize-base-url nil))
  (should-not (hermes-dashboard-transport--normalize-base-url ""))
  (should-not (hermes-dashboard-transport--normalize-base-url "   "))
  (should (equal (hermes-dashboard-transport--normalize-base-url
                  "https://dash.example/hermes/")
                 "https://dash.example/hermes")))

(ert-deftest hermes-transport-dashboard-parses-set-cookie-headers ()
  (let ((buffer (generate-new-buffer " *hermes-test-http*")))
    (unwind-protect
        (with-current-buffer buffer
          (insert "HTTP/1.1 200 OK\r\n"
                  "Set-Cookie: access=access-cookie; Path=/; HttpOnly\r\n"
                  "Set-Cookie: refresh=refresh-cookie; Path=/; HttpOnly\r\n"
                  "Content-Type: application/json\r\n\r\n"
                  "{\"ok\": true}")
          (let ((response (hermes-dashboard-transport--parse-http-response-buffer
                           buffer)))
            (should (= (plist-get response :status) 200))
            (should (equal (hermes-dashboard-transport--response-cookie-header
                            response)
                           "access=access-cookie; refresh=refresh-cookie"))
            (should (string-match-p "\"ok\""
                                    (plist-get response :body-text)))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest hermes-transport-dashboard-http-error-skips-json-body-parse ()
  (let (buffer message)
    (cl-letf (((symbol-function 'url-retrieve)
               (lambda (_url callback &rest _args)
                 (setq buffer (generate-new-buffer " *hermes-test-http*"))
                 (with-current-buffer buffer
                   (insert "HTTP/1.1 401 Unauthorized\r\n\r\nnot json secret-token"))
                 (with-current-buffer buffer (funcall callback nil))
                 buffer)))
      (hermes--promise-catch
       (hermes-dashboard-transport--default-http-request-async
        "http://dash.example/api/status?token=secret-token"
        :secrets '("secret-token"))
       (lambda (reason) (setq message (cadr reason))))
      (should (string-match-p "HTTP 401" message))
      (should (string-match-p "token=<redacted>" message))
      (should-not (string-match-p "secret-token" message))
      (should-not (buffer-live-p buffer)))))

(ert-deftest hermes-transport-dashboard-http-error-includes-json-detail ()
  "REST errors include backend JSON detail and still redact secrets."
  (let (buffer message)
    (cl-letf (((symbol-function 'url-retrieve)
               (lambda (_url callback &rest _args)
                 (setq buffer (generate-new-buffer " *hermes-test-http*"))
                 (with-current-buffer buffer
                   (insert "HTTP/1.1 400 Bad Request\r\n"
                           "Content-Type: application/json\r\n\r\n"
                           "{\"detail\": \"the 'default' board cannot be removed secret-token\"}"))
                 (with-current-buffer buffer (funcall callback nil))
                 buffer)))
      (hermes--promise-catch
       (hermes-dashboard-transport--default-http-request-async
        "http://dash.example/api/plugins/kanban/boards/default?token=secret-token"
        :secrets '("secret-token"))
       (lambda (reason) (setq message (cadr reason))))
      (should (string-match-p "HTTP 400" message))
      (should (string-match-p "default.*cannot be removed" message))
      (should (string-match-p "token=<redacted>" message))
      (should-not (string-match-p "secret-token" message))
      (should-not (buffer-live-p buffer)))))

(ert-deftest hermes-transport-dashboard-http-result-ok-on-2xx ()
  (let ((response (list :status 200 :headers nil
                        :body-text "{\"ok\": true}")))
    (pcase (hermes-dashboard-transport--http-result response "http://x" nil)
      (`(ok . ,r) (should (equal (hermes-transport--get (plist-get r :body) 'ok) t)))
      (other (ert-fail (format "expected ok, got %S" other))))))

(ert-deftest hermes-transport-dashboard-http-result-error-redacts ()
  (let ((response (list :status 404 :headers nil
                        :body-text "{\"detail\": \"no board secret-token\"}")))
    (pcase (hermes-dashboard-transport--http-result
            response "http://x?token=<redacted>" '("secret-token"))
      (`(error hermes-dashboard-http-error ,message ,status)
       (should (= status 404))
       (should (string-match-p "HTTP 404" message))
       (should (string-match-p "no board <redacted>" message))
       (should-not (string-match-p "secret-token" message)))
      (other (ert-fail (format "expected error, got %S" other))))))

(ert-deftest hermes-transport-dashboard-http-result-error-on-non-json-2xx ()
  "A 2xx status with a non-JSON body yields an error result, not a signal."
  (let ((response (list :status 200 :headers nil
                        :body-text "<html>proxy login secret-token</html>")))
    (pcase (hermes-dashboard-transport--http-result
            response "http://x?token=<redacted>" '("secret-token"))
      (`(error hermes-dashboard-http-error ,message ,status)
       (should (= status 200))
       (should (string-match-p "non-JSON body" message))
       (should (string-match-p "HTTP 200" message))
       (should-not (string-match-p "secret-token" message)))
      (other (ert-fail (format "expected error, got %S" other))))))

(ert-deftest hermes-transport-dashboard-basic-auth-request-descriptor ()
  "The pure builder yields the password-login request plist."
  (let ((request (hermes-dashboard-transport--basic-auth-request
                  "http://dash.example" "basic" "admin" "hunter2")))
    (should (equal (plist-get request :url)
                   "http://dash.example/auth/password-login"))
    (should (equal (plist-get request :method) "POST"))
    (should (equal (plist-get request :headers)
                   '(("Content-Type" . "application/json"))))
    (should (equal (plist-get request :body)
                   '((provider . "basic")
                     (username . "admin")
                     (password . "hunter2")
                     (next . ""))))
    (should (equal (plist-get request :secrets) '("hunter2")))))

(ert-deftest hermes-transport-dashboard-http-json-async-returns-promise ()
  (let* (captured
         (hermes-dashboard-transport-http-request-async-function
          (cl-function
           (lambda (url &key method headers data secrets)
             (ignore secrets)
             (setq captured (list url method headers data))
             (hermes--promise-resolved
              (list :status 200 :body '((ok . t)))))))
         result)
    (hermes--promise-then
     (hermes-dashboard-transport--http-json-async
      "http://x" :method "POST" :body '((a . 1)))
     (lambda (response) (setq result response)))
    (should (equal (plist-get result :body) '((ok . t))))
    (should (equal (nth 1 captured) "POST"))
    (should (assoc "Accept" (nth 2 captured)))))

(ert-deftest hermes-transport-dashboard-http-json-utf8-wire-roundtrip ()
  "JSON requests carry UTF-8 bytes and byte lengths through native url.el."
  (dolist (text '(nil "ASCII" "Synthetic reply α — café 漢字 🎵\nnext"))
    (let* ((url-proxy-services nil)
           (hermes-dashboard-transport-http-request-async-function
            #'hermes-dashboard-transport--default-http-request-async)
           (body (and text `((text . ,text) (flag . :false)
                             (nothing . :null) (items . []))))
           (expected (and text
                          (encode-coding-string
                           (concat "{\"text\":\""
                                   (string-replace "\n" "\\n" text)
                                   "\",\"flag\":false,\"nothing\":null,\"items\":[]}")
                           'utf-8 t)))
           request)
      (hermes-test--with-http-server
       (lambda (peer wire)
         (setq request wire)
         (hermes-test--http-reply
          peer 200 (substring wire (+ 4 (string-match "\r\n\r\n" wire)))))
       (lambda (base)
         (let ((promise
                (hermes-dashboard-transport--http-json-async
                 base :method "POST" :body body
                 :headers '(("Content-Type" . "application/json")))))
           (hermes-test--http-wait
            (lambda () (not (eq (hermes--promise-state promise) 'pending))))
           (should (eq (hermes--promise-state promise) 'resolved))
           (should request)
           (let* ((end (+ 4 (string-match "\r\n\r\n" request)))
                  (headers (substring request 0 end))
                  (bytes (substring request end))
                  (case-fold-search t)
                  (content-length
                   (and (string-match "Content-Length: *\\([0-9]+\\)" headers)
                        (string-to-number (match-string 1 headers)))))
             (should-not (multibyte-string-p bytes))
             (should (equal bytes (or expected "")))
             (if expected
                 (progn
                   (should content-length)
                   (should (= content-length (length expected)))
                   (let ((reply (json-parse-string
                                 (plist-get (hermes--promise-value promise) :body-text)
                                 :object-type 'alist :null-object :null
                                 :false-object :false)))
                     (should (equal reply body)))
                   (should (equal (alist-get 'text
                                            (plist-get (hermes--promise-value promise) :body))
                                  text)))
               (should-not content-length)
               (should-not (plist-get (hermes--promise-value promise) :body))))))))))

(ert-deftest hermes-transport-dashboard-http-cancel-releases-exact-owner ()
  "Cancellation closes resources but cannot clear a successor owner."
  (let ((client (make-hermes-dashboard-transport-client))
        successor buffer cancelled deleted reason rejections)
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (&rest _args) 'request-timer))
              ((symbol-function 'cancel-timer)
               (lambda (timer) (setq cancelled timer)))
              ((symbol-function 'url-retrieve)
               (lambda (&rest _args)
                 (setq buffer (generate-new-buffer " *hermes-http-owned*"))))
              ((symbol-function 'get-buffer-process)
               (lambda (_buffer) (and (not deleted) 'request-process)))
              ((symbol-function 'process-live-p)
               (lambda (_process) (not deleted)))
              ((symbol-function 'delete-process)
               (lambda (process) (setq deleted process))))
      (unwind-protect
          (let ((promise
                 (hermes-dashboard-transport--default-http-request-async
                  "http://dash.example/api/status"
                  :cancel-setter
                  (lambda (expected next)
                    (hermes-dashboard-transport--startup-cancel-setter
                     client expected next)))))
            (hermes--promise-catch
             promise
             (lambda (value)
               (setq reason value rejections (1+ (or rejections 0)))))
            (let ((cancel (hermes-dashboard-transport-client-startup-cancel
                           client)))
              (setq successor (lambda ()))
              (setf (hermes-dashboard-transport-client-startup-cancel client)
                    successor)
              (funcall cancel)
              (funcall cancel))
            (should (= rejections 1))
            (should (string-match-p "superseded" reason))
            (should (eq cancelled 'request-timer))
            (should (eq deleted 'request-process))
            (should-not (buffer-live-p buffer))
            (should (eq (hermes-dashboard-transport-client-startup-cancel client)
                        successor)))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(defun hermes-test--cancels-http-stage (suffix starter &optional cancel-client)
  "Assert cancelling a client closes STARTER's request ending in SUFFIX."
  (let (buffer cancelled deleted requested)
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (&rest _args) 'request-timer))
              ((symbol-function 'cancel-timer)
               (lambda (timer) (setq cancelled timer)))
              ((symbol-function 'url-retrieve)
               (lambda (url &rest _args)
                 (setq requested url
                       buffer (generate-new-buffer " *hermes-owned-stage*"))))
              ((symbol-function 'get-buffer-process)
               (lambda (_buffer) (and (not deleted) 'request-process)))
              ((symbol-function 'process-live-p) (lambda (_) (not deleted)))
              ((symbol-function 'delete-process)
               (lambda (process) (setq deleted process))))
      (unwind-protect
          (let* ((client (make-hermes-dashboard-transport-client :refcount 1))
                 (setter (lambda (expected next)
                           (hermes-dashboard-transport--startup-cancel-setter
                            client expected next))))
            (funcall starter setter)
            (should (string-suffix-p suffix requested))
            (should (functionp
                     (hermes-dashboard-transport-client-startup-cancel client)))
            (funcall (or cancel-client #'hermes-dashboard-transport-stop)
                     client)
            (should (eq cancelled 'request-timer))
            (should (eq deleted 'request-process))
            (should-not (buffer-live-p buffer))
            (should-not (hermes-dashboard-transport-client-startup-cancel
                         client)))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest hermes-transport-dashboard-stop-cancels-native-status-http ()
  "Stop aborts an in-flight native status request."
  (hermes-test--cancels-http-stage
   "/api/status"
   (lambda (setter) (hermes-dashboard-transport--remote-status-async
                     "http://dash.example" setter))))

(ert-deftest hermes-transport-dashboard-stop-cancels-native-refresh-http ()
  "Stop aborts an in-flight native refresh request."
  (hermes-test--cancels-http-stage
   "/auth/native/refresh"
   (lambda (setter)
     (hermes-dashboard-transport--native-refresh-async
      "http://dash.example" '(:access-token "old-access"
        :refresh-token "old-refresh"
        :expires-at 1 :provider "oauth")
      setter))))

(ert-deftest hermes-transport-dashboard-stop-cancels-native-ticket-http ()
  "Stop aborts an in-flight native WebSocket ticket request."
  (hermes-test--cancels-http-stage
   "/api/auth/ws-ticket"
   (lambda (setter)
     (hermes-dashboard-transport--native-ticket-async
      "dash.example" 9119 "http://dash.example" '(:access-token "access"
        :refresh-token "refresh") setter))))

(ert-deftest hermes-transport-dashboard-reconnect-cancels-native-status-http ()
  "Manual reconnect aborts and forgets its in-flight status request."
  (hermes-test--cancels-http-stage
   "/api/status"
   (lambda (setter)
     (hermes-dashboard-transport--remote-status-async
      "http://dash.example" setter))
   (lambda (client)
     (cl-letf (((symbol-function
                 'hermes-dashboard-transport--reconnect-attempt)
                #'ignore)
               ((symbol-function
                 'hermes-dashboard-transport--arm-ready-timeout)
                #'ignore))
       (hermes-dashboard-transport-reconnect client)))))

(ert-deftest hermes-transport-dashboard-has-no-blocking-rest-stack ()
  "Production sources cannot reach the retired synchronous HTTP executor."
  (dolist (file (directory-files
                (file-name-directory
                 (symbol-file 'hermes-dashboard-transport-api-request-async))
                t "\\.el\\'"))
    (with-temp-buffer
      (insert-file-contents file)
      (should-not (re-search-forward
                   "([ \t\n]*url-retrieve-synchronously\\_>" nil t))))
  (dolist (symbol '(hermes-dashboard-transport--default-http-request
                    hermes-dashboard-transport--http-json
                    hermes-dashboard-transport--http-json-request
                    hermes-dashboard-transport--api-basic-auth
                    hermes-dashboard-transport--api-authenticate
                    hermes-dashboard-transport-api-auth
                    hermes-dashboard-transport-api-request
                    hermes-dashboard-transport-profile-list
                    hermes-dashboard-transport-active-profile))
    (should-not (fboundp symbol)))
  (should-not (boundp 'hermes-dashboard-transport-http-request-function)))

(ert-deftest hermes-transport-dashboard-profile-list-remains-asynchronous ()
  "The public profile reader returns pending without waiting for HTTP."
  (let* ((client (make-hermes-dashboard-transport-client
                  :base-url "http://dash.example" :token "fixture-token"))
         (hermes-dashboard-transport--profile-cache nil)
         callback buffer)
    (unwind-protect
        (cl-letf (((symbol-function 'url-retrieve-synchronously)
                   (lambda (&rest _) (ert-fail "Blocking REST request")))
                  ((symbol-function 'url-retrieve)
                   (lambda (_url then &rest _)
                     (setq callback then
                           buffer (generate-new-buffer " *hermes-http-pending*")))))
          (let ((promise (hermes-dashboard-transport-profile-list-async client)))
            (should (eq (hermes--promise-state promise) 'pending))
            (should-not (hermes-dashboard-transport-cached-profile-list client))
            (with-current-buffer buffer
              (insert "HTTP/1.1 200 OK\r\n\r\n{\"profiles\":[]}")
              (funcall callback nil))
            (should (eq (hermes--promise-state promise) 'resolved))
            (should (equal (hermes--promise-value promise)
                           (hermes-dashboard-transport-cached-profile-list client)))
            (should-not (buffer-live-p buffer))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest hermes-transport-dashboard-api-request-async-token-auth ()
  (let* ((hermes-dashboard-transport--api-auth nil)
         (hermes-dashboard-transport-remote-auth-method 'token)
         (calls nil)
         (hermes-dashboard-transport-http-request-async-function
          (lambda (url &rest args)
            (push (cons url args) calls)
            (hermes--promise-resolved (list :status 200 :body '((ok . t))))))
         result)
    (cl-letf (((symbol-function 'hermes-dashboard-transport--remote-token-secret)
               (lambda (&rest _) "tok"))
              ((symbol-function 'hermes-dashboard-transport--api-base-url)
               (lambda () "http://dash.example")))
      (hermes--promise-then
       (hermes-dashboard-transport-api-request-async "GET" "/api/profiles")
       (lambda (body) (setq result body))))
    (should (equal result '((ok . t))))
    (should-not (cl-find-if (lambda (c) (string-match-p "/api/status" (car c)))
                            calls))
    (let ((headers (plist-get (cdr (car calls)) :headers)))
      (should (equal (cdr (assoc "X-Hermes-Session-Token" headers)) "tok")))))

(ert-deftest hermes-transport-dashboard-api-request-async-with-client ()
  (let* ((client (make-hermes-dashboard-transport-client
                  :host "127.0.0.1" :port 9119 :token "ctok"
                  :base-url "http://127.0.0.1:9119"))
         (calls nil)
         (hermes-dashboard-transport-http-request-async-function
          (lambda (url &rest args)
            (push (cons url args) calls)
            (hermes--promise-resolved (list :status 200 :body '((ok . t))))))
         result)
    (hermes--promise-then
     (hermes-dashboard-transport-api-request-async
      "GET" "/api/profiles" :client client)
     (lambda (body) (setq result body)))
    (should (equal result '((ok . t))))
    (let ((headers (plist-get (cdr (car calls)) :headers)))
      (should (equal (cdr (assoc "X-Hermes-Session-Token" headers)) "ctok")))))

(defun hermes-test--http-status-authority ()
  "Exercise async policy through the real HTTP response boundary."
  (dolist (case '(("GET" 500 "nested (HTTP 401) fixture-secret" 1 0)
                  ("GET" 403 "nested (HTTP 401) fixture-secret" 1 0)
                  ("GET" 401 "nested (HTTP 500) fixture-secret" 2 1)
                  ("POST" 401 "rejected fixture-secret" 1 0)
                  ("PUT" 500 "nested (HTTP 401) fixture-secret" 1 0)
                  ("DELETE" 403 "nested (HTTP 401) fixture-secret" 1 0)))
    (pcase-let* ((`(,method ,status ,detail ,expected ,expected-auth) case)
                 (base "http://status.example")
                 (auth (list :base-url base :secrets '("fixture-secret")))
                 (hermes-dashboard-transport-url base)
                 (hermes-dashboard-transport--api-auth auth)
                 (hermes-dashboard-transport-http-request-async-function
                  #'hermes-dashboard-transport--default-http-request-async)
                 (dispatches 0) (refreshes 0) (reason nil) (result nil))
      (cl-labels ((response ()
                   (cl-incf dispatches)
                   (let ((buffer (generate-new-buffer " *hermes-http-status*")))
                     (with-current-buffer buffer
                       (insert (format "HTTP/1.1 %d Test\r\n\r\n%s"
                                       (if (> dispatches 1) 200 status)
                                       (if (> dispatches 1) "{\"ok\": true}"
                                         (json-serialize `((detail . ,detail)))))))
                     buffer))
                  (authenticate ()
                    (cl-incf refreshes)
                    (copy-sequence auth)))
        (cl-letf (((symbol-function 'url-retrieve)
                   (lambda (_url callback &rest _)
                     (let ((buffer (response)))
                       (with-current-buffer buffer
                         (funcall callback (list :error `(error http ,status))))
                       buffer)))
                  ((symbol-function 'hermes-dashboard-transport--api-authenticate-async)
                   (lambda () (hermes--promise-resolved (authenticate)))))
          (hermes--promise-then
           (hermes-dashboard-transport-api-request-async method "/x")
           (lambda (body) (setq result body))
           (lambda (err) (setq reason err)))))
      (should (= dispatches expected))
      (should (= refreshes expected-auth))
      (if (= expected 2)
          (should (equal result '((ok . t))))
        (should (stringp reason))
        (should (string-match-p (format "HTTP %d" status) reason))
        (should-not (string-match-p "fixture-secret" reason))
        (if (= status 401)
            (should-not hermes-dashboard-transport--api-auth)
          (should (eq auth hermes-dashboard-transport--api-auth)))))))

(ert-deftest hermes-transport-http-status-authority-async ()
  "Async recovery uses status; public errors remain sanitized strings."
  (hermes-test--http-status-authority))

(ert-deftest hermes-transport-dashboard-api-request-async-retries-get-once ()
  (let* ((hermes-dashboard-transport--api-auth nil)
         (hermes-dashboard-transport-remote-auth-method 'token)
         (n 0)
         (auth-count 0)
         (hermes-dashboard-transport-http-request-async-function
          (lambda (&rest _)
            (setq n (1+ n))
            (if (= n 1)
                (hermes--promise-rejected
                 '(hermes-dashboard-http-error "Hermes dashboard request failed at x (HTTP 401)" 401))
              (hermes--promise-resolved (list :status 200 :body '((ok . t)))))))
         result reason)
    (cl-letf (((symbol-function 'hermes-dashboard-transport--remote-token-secret)
               (lambda (&rest _) (setq auth-count (1+ auth-count)) "tok"))
              ((symbol-function 'hermes-dashboard-transport--api-base-url)
               (lambda () "http://dash.example")))
      (hermes--promise-then
       (hermes-dashboard-transport-api-request-async "GET" "/x")
       (lambda (b) (setq result b))
       (lambda (r) (setq reason r))))
    (should (equal result '((ok . t))))
    (should (null reason))
    (should (= n 2))
    (should (>= auth-count 2))))

(ert-deftest hermes-transport-dashboard-api-request-async-no-retry-on-404 ()
  "A non-auth failure is not retried through re-authentication."
  (let* ((hermes-dashboard-transport--api-auth nil)
         (hermes-dashboard-transport-remote-auth-method 'token)
         (n 0)
         (hermes-dashboard-transport-http-request-async-function
          (lambda (&rest _)
            (setq n (1+ n))
            (hermes--promise-rejected
             "Hermes dashboard request failed at x (HTTP 404)")))
         reason)
    (cl-letf (((symbol-function 'hermes-dashboard-transport--remote-token-secret)
               (lambda (&rest _) "tok"))
              ((symbol-function 'hermes-dashboard-transport--api-base-url)
               (lambda () "http://dash.example")))
      (hermes--promise-catch
       (hermes-dashboard-transport-api-request-async "GET" "/x")
       (lambda (r) (setq reason r))))
    (should (= n 1))
    (should (string-match-p "HTTP 404" reason))))

(ert-deftest hermes-transport-dashboard-api-auth-invalidates-on-url-change ()
  "Cached REST auth is dropped when the configured dashboard URL changes."
  (let ((hermes-dashboard-transport--api-auth
         '(:base-url "http://old.example" :headers nil :secrets nil)))
    (cl-letf (((symbol-function 'hermes-dashboard-transport--api-base-url)
               (lambda () "http://new.example")))
      (should (hermes-dashboard-transport--api-auth-stale-p)))
    (cl-letf (((symbol-function 'hermes-dashboard-transport--api-base-url)
               (lambda () "http://old.example")))
      (should-not (hermes-dashboard-transport--api-auth-stale-p)))))

(ert-deftest hermes-transport-dashboard-cached-profile-list-serves-current-url ()
  "A stored profile payload is served only while the dashboard URL matches."
  (let ((hermes-dashboard-transport--profile-cache nil))
    (cl-letf (((symbol-function 'hermes-dashboard-transport--api-base-url)
               (lambda () "http://dash.example")))
      (hermes-dashboard-transport--store-profile-cache
       '((profiles . (((name . "default"))))))
      (should (equal (hermes-dashboard-transport-cached-profile-list)
                     '((profiles . (((name . "default"))))))))
    (cl-letf (((symbol-function 'hermes-dashboard-transport--api-base-url)
               (lambda () "http://other.example")))
      (should-not (hermes-dashboard-transport-cached-profile-list)))))

(ert-deftest hermes-transport-dashboard-profile-list-async-warms-cache ()
  "Resolving the async profile list stores the payload in the cache."
  (let ((hermes-dashboard-transport--profile-cache nil)
        (payload '((profiles . (((name . "default")))))))
    (cl-letf (((symbol-function 'hermes-dashboard-transport--api-base-url)
               (lambda () "http://dash.example"))
              ((symbol-function 'hermes-dashboard-transport-api-request-async)
               (lambda (&rest _) (hermes--promise-resolved payload))))
      (let (resolved)
        (hermes--promise-then
         (hermes-dashboard-transport-profile-list-async)
         (lambda (value) (setq resolved value)))
        (should (equal resolved payload))
        (should (equal (hermes-dashboard-transport-cached-profile-list)
                       payload))))))

(ert-deftest hermes-transport-profile-cache-uses-explicit-client-endpoint ()
  "An explicit client's profiles are cached under that client's endpoint."
  (let* ((hermes-dashboard-transport--profile-cache nil)
         (hermes-dashboard-transport-url "http://configured.example:9119")
         (client (make-hermes-dashboard-transport-client
                  :base-url "http://client.example:8123" :token "token"))
         (payload '((profiles . (((name . "client-profile")))))))
    (cl-letf (((symbol-function 'hermes-dashboard-transport-api-request-async)
               (lambda (&rest _) (hermes--promise-resolved payload))))
      (hermes-dashboard-transport-profile-list-async client)
      (should (equal (hermes-dashboard-transport-cached-profile-list client)
                     payload))
      (should-not (hermes-dashboard-transport-cached-profile-list)))))

(ert-deftest hermes-transport-profile-cache-keeps-request-endpoint-after-url-change ()
  "A late profile response stays associated with its captured request endpoint."
  (let ((hermes-dashboard-transport--profile-cache nil)
        (hermes-dashboard-transport-url "http://a.example:9119")
        (request (hermes--promise-make))
        (payload '((profiles . (((name . "from-a")))))))
    (cl-letf (((symbol-function 'hermes-dashboard-transport-api-request-async)
               (lambda (&rest _) request)))
      (hermes-dashboard-transport-profile-list-async)
      (setq hermes-dashboard-transport-url "http://b.example:9119")
      (hermes--promise-resolve request payload)
      (should-not (hermes-dashboard-transport-cached-profile-list))
      (setq hermes-dashboard-transport-url "http://a.example:9119")
      (should (equal (hermes-dashboard-transport-cached-profile-list)
                     payload)))))

(ert-deftest hermes-transport-profile-cache-is-independent-per-client ()
  "Two clients retain independent profile lists under their own endpoints."
  (let* ((hermes-dashboard-transport--profile-cache nil)
         (client-a (make-hermes-dashboard-transport-client
                    :base-url "http://a.example:9119" :token "a"))
         (client-b (make-hermes-dashboard-transport-client
                    :base-url "http://b.example:9119" :token "b"))
         (payload-a '((profiles . (((name . "a"))))))
         (payload-b '((profiles . (((name . "b")))))))
    (cl-letf (((symbol-function 'hermes-dashboard-transport-api-request-async)
               (lambda (&rest args)
                 (hermes--promise-resolved
                  (if (eq (plist-get args :client) client-a)
                      payload-a payload-b)))))
      (hermes-dashboard-transport-profile-list-async client-a)
      (hermes-dashboard-transport-profile-list-async client-b)
      (should (equal (hermes-dashboard-transport-cached-profile-list client-a)
                     payload-a))
      (should (equal (hermes-dashboard-transport-cached-profile-list client-b)
                     payload-b)))))

(ert-deftest hermes-transport-cached-model-options-serves-current-url ()
  "A stored model-options payload is served only while the dashboard URL matches."
  (let ((hermes-dashboard-transport--model-options-cache nil)
        (hermes-dashboard-transport--model-options-requests nil)
        (payload '((providers . (((slug . "p1")))))))
    (cl-letf (((symbol-function 'hermes-dashboard-transport--api-base-url)
               (lambda () "http://dash.example")))
      (hermes-dashboard-transport--store-model-options payload)
      (should (equal (hermes-dashboard-transport-cached-model-options) payload)))
    (cl-letf (((symbol-function 'hermes-dashboard-transport--api-base-url)
               (lambda () "http://other.example")))
      (should-not (hermes-dashboard-transport-cached-model-options)))))

(ert-deftest hermes-transport-invalidate-model-options-clears-cache ()
  "Invalidation discards a stored model-options payload."
  (let ((hermes-dashboard-transport--model-options-cache nil)
        (hermes-dashboard-transport--model-options-requests nil))
    (cl-letf (((symbol-function 'hermes-dashboard-transport--api-base-url)
               (lambda () "http://dash.example")))
      (hermes-dashboard-transport--store-model-options '((providers . nil)))
      (should (hermes-dashboard-transport-cached-model-options))
      (hermes-dashboard-transport-invalidate-model-options)
      (should-not (hermes-dashboard-transport-cached-model-options)))))

(ert-deftest hermes-transport-model-options-cached-serves-cache-without-fetch ()
  "A cache hit resolves from the cache and never calls the RPC."
  (let ((hermes-dashboard-transport--model-options-cache nil)
        (hermes-dashboard-transport--model-options-requests nil)
        (payload '((providers . (((slug . "cached"))))))
        fetched resolved)
    (cl-letf (((symbol-function 'hermes-dashboard-transport--api-base-url)
               (lambda () "http://dash.example"))
              ((symbol-function 'hermes-dashboard-transport-model-options)
               (lambda (&rest _) (setq fetched t))))
      (hermes-dashboard-transport--store-model-options payload)
      (hermes-dashboard-transport-model-options-cached
       'client :resolve (lambda (result) (setq resolved result)))
      (should (equal resolved payload))
      (should-not fetched))))

(ert-deftest hermes-transport-model-options-cached-force-refetches ()
  "FORCE bypasses a populated cache, refetches, and stores the fresh payload."
  (let ((hermes-dashboard-transport--model-options-cache nil)
        (hermes-dashboard-transport--model-options-requests nil)
        (fresh '((providers . (((slug . "fresh"))))))
        fetched)
    (cl-letf (((symbol-function 'hermes-dashboard-transport--api-base-url)
               (lambda () "http://dash.example"))
              ((symbol-function 'hermes-dashboard-transport-model-options)
               (lambda (_client &rest args)
                 (setq fetched t)
                 (funcall (plist-get args :resolve) fresh))))
      (hermes-dashboard-transport--store-model-options '((providers . (((slug . "stale"))))))
      (hermes-dashboard-transport-model-options-cached 'client :force t)
      (should fetched)
      (should (equal (hermes-dashboard-transport-cached-model-options) fresh)))))

(ert-deftest hermes-transport-model-options-cached-stores-on-fetch ()
  "A cache miss fetches over the RPC and stores the resolved payload."
  (let ((hermes-dashboard-transport--model-options-cache nil)
        (hermes-dashboard-transport--model-options-requests nil)
        (payload '((providers . (((slug . "p1"))))))
        resolved)
    (cl-letf (((symbol-function 'hermes-dashboard-transport--api-base-url)
               (lambda () "http://dash.example"))
              ((symbol-function 'hermes-dashboard-transport-model-options)
               (lambda (_client &rest args)
                 (funcall (plist-get args :resolve) payload))))
      (hermes-dashboard-transport-model-options-cached
       'client :resolve (lambda (result) (setq resolved result)))
      (should (equal resolved payload))
      (should (equal (hermes-dashboard-transport-cached-model-options) payload)))))

(ert-deftest hermes-transport-model-cache-keeps-newer-refresh ()
  "An older warmup cannot overwrite a newer accepted forced refresh."
  (let ((hermes-dashboard-transport--model-options-cache nil)
        (hermes-dashboard-transport--model-options-requests nil)
        (client (make-hermes-dashboard-transport-client
                 :base-url "http://models.example"))
        (fresh '((providers . (((slug . "Qwen"))))))
        callbacks)
    (cl-letf (((symbol-function 'hermes-dashboard-transport-model-options)
               (lambda (_client &rest args)
                 (push (plist-get args :resolve) callbacks))))
      (hermes-dashboard-transport-model-options-cached client)
      (hermes-dashboard-transport-model-options-cached client :force t)
      (funcall (car callbacks) fresh)
      (funcall (cadr callbacks) '((providers . (((slug . "Devstral"))))))
      (should (equal (hermes-dashboard-transport-cached-model-options client)
                     fresh)))))

(ert-deftest hermes-transport-model-cache-invalidation-retires-pending-fetch ()
  "A late reply cannot repopulate the cache after explicit invalidation."
  (let ((hermes-dashboard-transport--model-options-cache nil)
        (hermes-dashboard-transport--model-options-requests nil)
        (client (make-hermes-dashboard-transport-client
                 :base-url "http://models.example"))
        resolve)
    (cl-letf (((symbol-function 'hermes-dashboard-transport-model-options)
               (lambda (_client &rest args)
                 (setq resolve (plist-get args :resolve)))))
      (hermes-dashboard-transport-model-options-cached client)
      (hermes-dashboard-transport-invalidate-model-options)
      (funcall resolve '((providers . (((slug . "Devstral"))))))
      (should-not (hermes-dashboard-transport-cached-model-options client)))))

(ert-deftest hermes-transport-model-cache-retires-wire-replies ()
  "Stop and reconnect reject old catalog replies without changing successors."
  (dolist (reconnect '(nil t))
    (let* ((hermes-dashboard-transport--model-options-cache nil)
           (hermes-dashboard-transport--model-options-requests nil)
           (hermes-dashboard-transport-request-timeout nil)
           (hermes-dashboard-transport-websocket-send-function #'ignore)
           (client (make-hermes-dashboard-transport-client
                    :base-url "http://models.example" :refcount 1))
           (old '((model . "Devstral")))
           (fresh '((model . "Qwen")))
           rejected)
      (unwind-protect
          (cl-letf (((symbol-function 'hermes-dashboard-transport--reconnect-attempt)
                     #'ignore))
            (hermes-dashboard-transport--store-model-options old "http://models.example")
            (let ((id (hermes-dashboard-transport-model-options-cached
                       client :force t :reject (lambda (_) (setq rejected t)))))
              (if reconnect
                  (hermes-dashboard-transport-reconnect client)
                (hermes-dashboard-transport-stop client))
              (should rejected)
              (should (equal (hermes-dashboard-transport-cached-model-options client) old))
              (let* ((successor (if reconnect client
                                  (make-hermes-dashboard-transport-client
                                   :base-url "http://models.example")))
                     (next (hermes-dashboard-transport-model-options-cached
                            successor :force t)))
                (when reconnect
                  (hermes--promise-resolve
                   (hermes-dashboard-transport-client-ready-promise client) client))
                (hermes-dashboard-transport--handle-frame
                 successor (hermes-dashboard-transport--encode-frame
                            `((jsonrpc . "2.0") (id . ,next) (result . ,fresh))))
                (hermes-dashboard-transport--handle-frame
                 client (hermes-dashboard-transport--encode-frame
                         `((jsonrpc . "2.0") (id . ,id) (result . ,old))))
                (should (equal (hermes-dashboard-transport-cached-model-options successor)
                               fresh)))))
        (hermes-dashboard-transport-stop client)))))

(ert-deftest hermes-transport-model-cache-is-independent-per-client ()
  "Two clients retain independent model catalogs under their own endpoints."
  (let* ((hermes-dashboard-transport--model-options-cache nil)
         (hermes-dashboard-transport--model-options-requests nil)
         (client-a (make-hermes-dashboard-transport-client
                    :base-url "http://a.example:9119" :token "a"))
         (client-b (make-hermes-dashboard-transport-client
                    :base-url "http://b.example:9119" :token "b"))
         (payload-a '((providers . (((slug . "a"))))))
         (payload-b '((providers . (((slug . "b"))))))
         callbacks)
    (cl-letf (((symbol-function 'hermes-dashboard-transport-model-options)
               (lambda (client &rest args)
                 (push (cons client (plist-get args :resolve)) callbacks))))
      (hermes-dashboard-transport-model-options-cached client-a)
      (hermes-dashboard-transport-model-options-cached client-b)
      (funcall (alist-get client-a callbacks) payload-a)
      (funcall (alist-get client-b callbacks) payload-b)
      (should (equal (hermes-dashboard-transport-cached-model-options client-a)
                     payload-a))
      (should (equal (hermes-dashboard-transport-cached-model-options client-b)
                     payload-b)))))

(ert-deftest hermes-transport-dashboard-start-auto-localhost-spawns ()
  (let (process-plist opened-url events)
    (cl-letf (((symbol-function 'hermes-dashboard-transport--generate-token)
               (lambda () "secret-token"))
              ((symbol-function 'hermes-dashboard-transport--pick-port)
               (lambda () 4567)))
      (let ((hermes-dashboard-transport-start-mode 'auto)
            (hermes-dashboard-transport-url "http://127.0.0.1:9119")
            (hermes-dashboard-transport-command "hermes")
            (hermes-dashboard-transport-ready-timeout nil)
            (hermes-dashboard-transport-make-process-function
             (lambda (&rest plist)
               (setq process-plist plist)
               'fake-process))
            (hermes-dashboard-transport-websocket-open-function
             (lambda (url _client)
               (setq opened-url url)
               'fake-websocket)))
        (let ((client (hermes-dashboard-transport-start
                       :callback (lambda (event) (push event events)))))
          (should (eq (hermes-dashboard-transport-client-process client)
                      'fake-process))
          (should (equal (plist-get process-plist :name) "hermes-dashboard"))
          (should (member "HERMES_DASHBOARD_SESSION_TOKEN=secret-token"
                          (plist-get process-plist :env)))
          (should (equal opened-url
                         "ws://127.0.0.1:9119/api/ws?token=secret-token"))
          (should (string-match-p "Starting Hermes dashboard"
                                  (format "%S" events)))
          (should-not (string-match-p "secret-token" (format "%S" events))))))))

(ert-deftest hermes-transport-dashboard-auto-remote-does-not-spawn ()
  (let (opened-url events)
    (let ((hermes-dashboard-transport-start-mode 'auto)
          (hermes-dashboard-transport-ready-timeout nil)
          (hermes-dashboard-transport-make-process-function
           (lambda (&rest _plist) (error "remote attach must not spawn")))
          (hermes-dashboard-transport-websocket-open-function
           (lambda (url _client)
             (setq opened-url url)
             'fake-websocket)))
      (let ((client (hermes-dashboard-transport-start
                     :host "100.64.0.10"
                     :port 9119
                     :token "remote-token"
                     :remote-auth-method 'token
                     :callback (lambda (event) (push event events)))))
        (should-not (hermes-dashboard-transport-client-process client))
        (should (equal opened-url
                       "ws://100.64.0.10:9119/api/ws?token=remote-token"))
        (should-not (string-match-p "remote-token" (format "%S" events)))
        (should (string-match-p "token=<redacted>" (format "%S" events)))))))

(ert-deftest hermes-transport-dashboard-token-auth-source-and-env-fallback ()
  (let (searches)
    (cl-letf (((symbol-function 'auth-source-search)
               (lambda (&rest args)
                 (push args searches)
                 (when (equal (plist-get args :host)
                              "http://100.64.0.10:9119")
                   (list (list :secret (lambda () "auth-token")))))))
      (should (equal (hermes-dashboard-transport--remote-token-secret
                      "http://100.64.0.10:9119")
                     "auth-token"))
      (should (plist-get (car searches) :user))
      (should (equal (plist-get (car searches) :port)
                     "hermes-dashboard-token"))))
  (let ((process-environment
         '("HERMES_DASHBOARD_SESSION_TOKEN=env-token")))
    (cl-letf (((symbol-function 'auth-source-search)
               (lambda (&rest _args) nil)))
      (should (equal (hermes-dashboard-transport--remote-token-secret
                      "http://100.64.0.10:9119")
                     "env-token"))))
  (let ((process-environment
         '("HERMES_DASHBOARD_SESSION_TOKEN=")))
    (cl-letf (((symbol-function 'auth-source-search)
               (lambda (&rest _args) nil)))
      (should-error (hermes-dashboard-transport--remote-token-secret
                     "http://100.64.0.10:9119" "")
                    :type 'user-error))))

(ert-deftest hermes-transport-dashboard-normalized-error-redacts-remote-secrets ()
  (let* ((client (make-hermes-dashboard-transport-client
                  :secrets '("cookie-secret" "ticket-secret")))
         (message (hermes-dashboard-transport--normalized-error-message
                   client "failed with cookie-secret and ticket-secret")))
    (should (string-match-p "<redacted>" message))
    (should-not (string-match-p "cookie-secret" message))
    (should-not (string-match-p "ticket-secret" message))))

(ert-deftest hermes-transport-dashboard-missing-token-error-actionable ()
  (let ((process-environment nil))
    (cl-letf (((symbol-function 'auth-source-search)
               (lambda (&rest _args) nil)))
      (let ((message (condition-case error
                         (progn
                           (hermes-dashboard-transport--remote-token-secret
                            "http://100.64.0.10:9119")
                           nil)
                       (user-error (error-message-string error)))))
        (should (string-match-p "hermes-dashboard-token" message))
        (should (string-match-p "HERMES_DASHBOARD_SESSION_TOKEN" message))))))

(ert-deftest hermes-transport-dashboard-basic-auth-uses-ticket-and-redacts ()
  (let ((password "basic-password-secret")
        (cookie-a "access=access-cookie-secret")
        (cookie-b "refresh=refresh-cookie-secret")
        (ticket "ticket-secret-abc")
        requests opened-url events)
    (cl-letf (((symbol-function 'auth-source-search)
               (lambda (&rest args)
                 (when (equal (plist-get args :port)
                              "hermes-dashboard-basic")
                   (list (list :user "admin"
                               :secret (lambda () password)))))))
      (let ((hermes-dashboard-transport-start-mode 'auto)
            (hermes-dashboard-transport-ready-timeout nil)
            (hermes-dashboard-transport-websocket-open-function
             (lambda (url _client)
               (setq opened-url url)
               'fake-websocket))
            (hermes-dashboard-transport-make-process-function
             (lambda (&rest _plist) (error "remote attach must not spawn")))
            (hermes-dashboard-transport-http-request-async-function
             (lambda (url &rest args)
               (push (list :url url
                           :method (plist-get args :method)
                           :headers (plist-get args :headers)
                           :data (plist-get args :data))
                     requests)
               (hermes--promise-resolved
                (cond
                 ((string-suffix-p "/api/status" url)
                  '(:status 200 :headers nil
                    :body ((auth_required . t)
                           (auth_providers . ("basic")))))
                 ((string-suffix-p "/auth/password-login" url)
                  `(:status 200
                    :headers (("set-cookie" . ,(concat cookie-a "; Path=/"))
                              ("set-cookie" . ,(concat cookie-b "; Path=/")))
                    :body ((ok . t))))
                 ((string-suffix-p "/api/auth/ws-ticket" url)
                  `(:status 200 :headers nil
                    :body ((ticket . ,ticket) (ttl_seconds . 30)))))))))
        (hermes-dashboard-transport-start
         :host "100.64.0.10"
         :port 9119
         :callback (lambda (event) (push event events)))
        (setq requests (nreverse requests))
        (should (equal opened-url
                       "ws://100.64.0.10:9119/api/ws?ticket=ticket-secret-abc"))
        (let* ((login (nth 1 requests))
               (ticket-request (nth 2 requests))
               (login-body (json-parse-string (plist-get login :data)
                                              :object-type 'alist)))
          (should (equal (hermes-transport--get login-body 'username) "admin"))
          (should (equal (hermes-transport--get login-body 'password) password))
          (should-not (string-match-p password (format "%S" ticket-request)))
          (should (equal (alist-get "Cookie" (plist-get ticket-request :headers)
                                    nil nil #'equal)
                         (concat cookie-a "; " cookie-b))))
        (let ((visible (format "%S" events)))
          (dolist (secret (list password cookie-a cookie-b ticket))
            (should-not (string-match-p (regexp-quote secret) visible)))
          (should (string-match-p "ticket=<redacted>" visible)))))))

(defconst hermes-test--basic-native-auth-status
  '((auth_required . t)
    (auth_providers . ("basic"))
    (auth_flows . ("cookie" "native_pkce")))
  "Dashboard status advertising both basic and native authentication.")

(ert-deftest hermes-transport-dashboard-auto-prefers-valid-stored-basic-auth ()
  "Auto auth uses one validated basic secret before starting native PKCE."
  (let ((status hermes-test--basic-native-auth-status)
        selected resolved credentials (secret-calls 0))
    (cl-letf (((symbol-function 'auth-source-search)
               (lambda (&rest args)
                 (when (equal (plist-get args :port) "hermes-dashboard-basic")
                   (list (list :user "admin"
                               :secret (lambda ()
                                         (cl-incf secret-calls)
                                         "password"))))))
              ((symbol-function 'hermes-dashboard-transport--remote-status-async)
               (lambda (&rest _) (hermes--promise-resolved status)))
              ((symbol-function 'hermes-dashboard-transport--remote-basic-auth-async)
               (lambda (_host _port _base _status &optional value _cancel _owner)
                 (setq selected 'basic credentials value)
                 (hermes--promise-resolved '(:kind ticket))))
              ((symbol-function 'hermes-dashboard-transport--remote-native-auth-async)
               (lambda (&rest _)
                 (setq selected 'native)
                 (hermes--promise-resolved '(:kind native)))))
      (hermes--promise-map
       (hermes-dashboard-transport--remote-auth-async
        "dash.example" 9119 "http://dash.example:9119" 'auto nil t)
       (lambda (auth) (setq resolved auth)))
      (should (eq selected 'basic))
      (should (equal credentials '(:username "admin" :password "password")))
      (should (= secret-calls 1))
      (should (eq (plist-get resolved :kind) 'ticket)))))

(ert-deftest hermes-transport-dashboard-auto-ignores-unusable-basic-secrets ()
  "Auto auth treats empty, invalid, and failing basic secrets as absent."
  (let ((status hermes-test--basic-native-auth-status))
    (dolist (secret (list "" (lambda () nil) (lambda () "")
                          (lambda () (error "private-secret-sentinel"))))
      (cl-letf (((symbol-function 'auth-source-search)
                 (lambda (&rest _)
                   (list (list :user "admin" :secret secret)))))
        (should (eq (hermes-dashboard-transport--preferred-auto-auth
                     "http://dash.example:9119" status)
                    'native))))))

(ert-deftest hermes-transport-dashboard-auto-ungated-skips-auth-source ()
  "Ungated auto auth does not inspect stored gated credentials."
  (let ((status '((auth_required . nil)
                  (auth_providers . ("basic"))
                  (auth_flows . ("native_pkce"))))
        searched)
    (cl-letf (((symbol-function 'auth-source-search)
               (lambda (&rest _)
                 (setq searched t)
                 nil)))
      (should (eq (hermes-dashboard-transport--preferred-auto-auth
                   "http://dash.example:9119" status)
                  'token))
      (should-not searched))))

(ert-deftest hermes-transport-dashboard-auto-uses-native-without-basic-auth ()
  "Auto auth uses native PKCE when no stored basic credentials exist."
  (let ((status hermes-test--basic-native-auth-status)
        selected)
    (cl-letf (((symbol-function 'auth-source-search) (lambda (&rest _) nil))
              ((symbol-function 'hermes-dashboard-transport--remote-status-async)
               (lambda (&rest _) (hermes--promise-resolved status)))
              ((symbol-function 'hermes-dashboard-transport--remote-basic-auth-async)
               (lambda (&rest _) (setq selected 'basic)))
              ((symbol-function 'hermes-dashboard-transport--remote-native-auth-async)
               (lambda (&rest _)
                 (setq selected 'native)
                 (hermes--promise-resolved '(:kind native)))))
      (hermes-dashboard-transport--remote-auth-async
       "dash.example" 9119 "http://dash.example:9119" 'auto nil t)
      (should (eq selected 'native)))))

(ert-deftest hermes-transport-dashboard-auto-rest-reuses-basic-credentials ()
  "Automatic asynchronous REST auth reuses validated credentials."
  (let ((status hermes-test--basic-native-auth-status)
        (hermes-dashboard-transport-url "http://dash.example:9119")
        (hermes-dashboard-transport-remote-auth-method 'auto)
        async-credentials async-result native-called
        (secret-calls 0))
    (cl-letf (((symbol-function 'auth-source-search)
               (lambda (&rest _)
                 (list (list :user "admin"
                             :secret (lambda ()
                                       (cl-incf secret-calls)
                                       "password")))))
              ((symbol-function 'hermes-dashboard-transport--remote-status-async)
               (lambda (&rest _) (hermes--promise-resolved status)))
              ((symbol-function 'hermes-dashboard-transport--api-basic-auth-async)
               (lambda (_base _status &optional credentials)
                 (setq async-credentials credentials)
                 (hermes--promise-resolved '(:headers (("Cookie" . "async"))))))
              ((symbol-function 'hermes-dashboard-transport--api-native-auth-async)
               (lambda (&rest _)
                 (setq native-called t)
                 (hermes--promise-resolved nil))))
      (hermes--promise-map
       (hermes-dashboard-transport--api-authenticate-async)
       (lambda (auth) (setq async-result auth)))
      (should (equal async-credentials
                     '(:username "admin" :password "password")))
      (should (equal (plist-get async-result :base-url)
                     "http://dash.example:9119"))
      (should (= secret-calls 1))
      (should-not native-called))))

(ert-deftest hermes-transport-dashboard-auto-basic-only-normalizes-secret-errors ()
  "Basic-only auto auth hides one failing secret resolution on every surface."
  (let ((status '((auth_required . t)
                  (auth_providers . ("basic"))
                  (auth_flows . ("cookie"))))
        (hermes-dashboard-transport-url "http://dash.example:9119")
        (hermes-dashboard-transport-remote-auth-method 'auto))
    (dolist (surface '(async-rest websocket))
      (let (reason (secret-calls 0))
        (cl-letf (((symbol-function 'auth-source-search)
                   (lambda (&rest _)
                     (list (list :user "admin"
                                 :secret (lambda ()
                                           (cl-incf secret-calls)
                                           (error "private-secret-sentinel"))))))
                  ((symbol-function 'hermes-dashboard-transport--remote-status-async)
                   (lambda (&rest _) (hermes--promise-resolved status))))
          (pcase surface
            ('async-rest
             (hermes--promise-catch
              (hermes-dashboard-transport--api-authenticate-async)
              (lambda (value) (setq reason value))))
            ('websocket
             (hermes--promise-catch
              (hermes-dashboard-transport--remote-auth-async
               "dash.example" 9119 "http://dash.example:9119" 'auto nil t)
              (lambda (value) (setq reason value)))))
          (should (= secret-calls 1))
          (should (string-match-p
                   "No Hermes dashboard basic credentials found" reason))
          (should-not (string-match-p "private-secret-sentinel" reason)))))))

(ert-deftest hermes-transport-dashboard-auto-basic-rejection-does-not-fallback ()
  "A selected basic login failure does not fall through to native PKCE."
  (let ((status hermes-test--basic-native-auth-status)
        credentials reason native-called (secret-calls 0))
    (cl-letf (((symbol-function 'auth-source-search)
               (lambda (&rest _)
                 (list (list :user "admin"
                             :secret (lambda ()
                                       (cl-incf secret-calls)
                                       "password")))))
              ((symbol-function 'hermes-dashboard-transport--remote-status-async)
               (lambda (&rest _) (hermes--promise-resolved status)))
              ((symbol-function 'hermes-dashboard-transport--remote-basic-auth-async)
               (lambda (_host _port _base _status &optional value _cancel _owner)
                 (setq credentials value)
                 (hermes--promise-rejected "basic-login-denied")))
              ((symbol-function 'hermes-dashboard-transport--remote-native-auth-async)
               (lambda (&rest _)
                 (setq native-called t)
                 (hermes--promise-resolved '(:kind native)))))
      (hermes--promise-catch
       (hermes-dashboard-transport--remote-auth-async
        "dash.example" 9119 "http://dash.example:9119" 'auto nil t)
       (lambda (value) (setq reason value)))
      (should (equal reason "basic-login-denied"))
      (should (equal credentials '(:username "admin" :password "password")))
      (should (= secret-calls 1))
      (should-not native-called))))

(ert-deftest hermes-transport-dashboard-oauth-only-remote-is-unsupported ()
  "Gated OAuth without native_pkce still rejects when no basic provider exists."
  (let (requests auth-source-called reason)
    (cl-letf (((symbol-function 'auth-source-search)
               (lambda (&rest _args) (setq auth-source-called t) nil)))
      (let ((hermes-dashboard-transport-start-mode 'auto)
            (hermes-dashboard-transport-ready-timeout nil)
            (hermes-dashboard-transport-http-request-async-function
             (lambda (url &rest _args)
               (push url requests)
               (hermes--promise-resolved
                '(:status 200 :headers nil
                  :body ((auth_required . t)
                         (auth_providers . ("oauth"))
                         (auth_flows . ("cookie")))))))
            (hermes-dashboard-transport-websocket-open-function
             (lambda (&rest _args) (error "must not open websocket"))))
        (let ((client (hermes-dashboard-transport-start
                       :host "100.64.0.10" :port 9119 :callback #'ignore)))
          ;; The fake request resolves synchronously, so the auth chain has
          ;; already rejected the ready promise by the time we subscribe.
          (hermes--promise-catch
           (hermes-dashboard-transport-client-ready-promise client)
           (lambda (r) (setq reason r))))
        (should (string-match-p "OAuth-only remote attach" reason))
        (should-not (string-match-p "token=" reason))
        (should-not auth-source-called)
        (should (equal (nreverse requests)
                       '("http://100.64.0.10:9119/api/status")))))))

(ert-deftest hermes-transport-dashboard-native-random-bytes-uses-csprng ()
  "Native entropy comes from openssl/head, not /dev/urandom seek or Emacs random."
  (let* ((wanted 32)
         (payload (apply #'unibyte-string (number-sequence 1 wanted)))
         calls)
    (cl-letf (((symbol-function 'executable-find)
               (lambda (program)
                 (member program '("openssl" "head"))))
              ((symbol-function 'call-process)
               (lambda (program infile destination _display &rest args)
                 (push (list program infile args) calls)
                 (with-current-buffer (if (bufferp destination)
                                         destination
                                       (current-buffer))
                   (set-buffer-multibyte nil)
                   (erase-buffer)
                   (insert payload))
                 0)))
      (should (equal (hermes-dashboard-transport--random-bytes wanted) payload))
      (should (equal (caar (reverse calls)) "openssl"))))
  (should-error (hermes-dashboard-transport--random-bytes 0))
  (cl-letf (((symbol-function 'executable-find) (lambda (_p) nil)))
    (should-error (hermes-dashboard-transport--random-bytes 16))))

(ert-deftest hermes-transport-dashboard-native-loopback-rejects-bad-requests ()
  "Only the exact callback target, authority and state authorize redemption."
  (dolist (line '("POST /callback?code=x&state=good-state HTTP/1.1"
                  "GET /other?code=x&state=good-state HTTP/1.1"
                  "GET /callback?code=x&state=bad HTTP/1.1"
                  "GET /callback?error=access_denied&state=good-state HTTP/1.1"
                  "GET /callback?code=a&code=b&state=good-state HTTP/1.1"
                  "GET /callback?code=x&state=good-state&state=bad HTTP/1.1"
                  "GET /callback?code=&state=good-state HTTP/1.1"
                  "GET /callback?code=x&state=good-state?discarded HTTP/1.1"
                  "GET /callback?code=x&state=good-state#fragment HTTP/1.1"
                  "GET http://127.0.0.1:54321/callback?code=x&state=good-state HTTP/1.1"))
    (should-error
     (hermes-dashboard-transport--native-parse-loopback
      (concat line "\r\nHost: 127.0.0.1:54321\r\n\r\n")
      "good-state" "127.0.0.1:54321") :type 'user-error)))

(ert-deftest hermes-transport-dashboard-native-loopback-validates-authority ()
  "Require one Host naming the listener, not an alias or foreign port."
  (dolist (headers '("" "Host: evil.example\r\n"
                     "Host: localhost:54321\r\n"
                     "Host: 127.0.0.1:54322\r\n"
                     "Host: 127.0.0.1\r\n"
                     "Host: user@127.0.0.1:54321\r\n"
                     "Host: 127.0.0.1:54321\r\nHost: evil.example\r\n"
                     "Host: 127.0.0.1:54321\r\nhost: 127.0.0.1:54321\r\n"
                     "Host : 127.0.0.1:54321\r\n"
                     "Host: 127.0.0.1:54321\r\n folded\r\n"))
    (should-error
     (hermes-dashboard-transport--native-parse-loopback
      (concat "GET /callback?code=ok&state=good-state HTTP/1.1\r\n"
              headers "\r\n")
      "good-state" "127.0.0.1:54321") :type 'user-error)))

(ert-deftest hermes-transport-dashboard-native-loopback-preserves-query ()
  "Split at the first question mark only; decode the complete query once."
  (dolist (query '("code=ok?literal?tail&state=good-state"
                   "code=ok%3Fliteral%3Ftail&state=good-state"
                   "state=good-state&code=ok?literal?tail"))
    (should
     (equal (hermes-dashboard-transport--native-parse-loopback
             (concat "GET /callback?" query " HTTP/1.1\r\n"
                     "hOsT:\t127.0.0.1:54321 \r\n\r\n")
             "good-state" "127.0.0.1:54321")
            '(:code "ok?literal?tail")))))

(ert-deftest hermes-transport-dashboard-native-login-loopback-lifecycle ()
  "Real fragmented callbacks preserve authority, literal codes and ownership."
  (dolist (case '(success foreign-host state-suffix stale-response cancel-response))
    (let* ((owner (make-hermes-dashboard-transport-client))
           (current t)
           (exchange (hermes--promise-make))
           (listen (symbol-function 'hermes-dashboard-transport--native-loopback-listen))
           (exchanges 0) (settlements 0)
           server peer callback request received fragment-seen)
      (unwind-protect
          (cl-letf (((symbol-function 'hermes-dashboard-transport--pkce-pair)
                     (lambda () '(:verifier "fixture-verifier" :challenge "challenge")))
                    ((symbol-function 'hermes-dashboard-transport--native-state)
                     (lambda () "fixture-state"))
                    ((symbol-function 'hermes-dashboard-transport--native-loopback-listen)
                     (lambda (then)
                       (setq callback then server (funcall listen then))))
                    ((symbol-function 'hermes-dashboard-transport--browse-url)
                     (lambda (url)
                       (should (process-live-p (plist-get server :process)))
                       (should (string-match-p
                                (regexp-quote
                                 (url-hexify-string (plist-get server :redirect-uri)))
                                url))))
                    ((symbol-function 'hermes-dashboard-transport--http-json-async)
                     (lambda (url &rest args)
                       (cl-incf exchanges)
                       (should (equal url "http://dash.example/auth/native/token"))
                       (should-not (process-live-p (plist-get server :process)))
                       (should (equal (plist-get args :body)
                                      '((code . "literal?code?tail")
                                        (code_verifier . "fixture-verifier"))))
                       (should (equal (plist-get args :secrets)
                                      '("literal?code?tail" "fixture-verifier")))
                       (should (eq (plist-get args :cancel-expected)
                                   (hermes-dashboard-transport-client-startup-cancel owner)))
                       exchange)))
            (let* ((promise
                    (hermes-dashboard-transport--native-login-async
                     "http://dash.example" "oauth"
                     (lambda (expected next)
                       (hermes-dashboard-transport--startup-cancel-setter
                        owner expected next))
                     (lambda () current)))
                   (listener (plist-get server :process))
                   (filter (process-filter listener)))
              (hermes--promise-then
               promise (lambda (_) (cl-incf settlements))
               (lambda (_) (cl-incf settlements)))
              (set-process-filter
               listener (lambda (process text)
                          (setq fragment-seen t)
                          (funcall filter process text)))
              (setq peer (make-network-process
                          :name "hermes-test-native-callback" :host "127.0.0.1"
                          :service (plist-get server :port) :noquery t
                          :coding 'binary :buffer nil
                          :filter (lambda (_process text)
                                    (setq received (concat received text))))
                    request
                    (format "GET /callback?state=fixture-state%s&code=literal?code?tail HTTP/1.1\r\nHost: %s\r\n"
                            (if (eq case 'state-suffix) "?untrusted" "")
                            (if (eq case 'foreign-host) "evil.example"
                              (format "127.0.0.1:%d" (plist-get server :port)))))
              (process-send-string peer request)
              (hermes-test--http-wait (lambda () fragment-seen))
              (should (= exchanges 0))
              (should (eq (hermes--promise-state promise) 'pending))
              (process-send-string peer "\r\n")
              (hermes-test--http-wait
               (lambda () (or (> exchanges 0) (> settlements 0))))
              (should-not (process-live-p listener))
              (if (memq case '(foreign-host state-suffix))
                  (should (= exchanges 0))
                (should (= exchanges 1))
                (should (eq (hermes--promise-state promise) 'pending))
                (pcase case
                  ('stale-response (setq current nil))
                  ('cancel-response
                   (funcall (hermes-dashboard-transport-client-startup-cancel owner))))
                (hermes--promise-resolve
                 exchange '(:body ((access_token . "fixture-access")
                                   (refresh_token . "fixture-refresh")
                                   (expires_in . 3600)))))
              (should (eq (hermes--promise-state promise)
                          (if (eq case 'success) 'resolved 'rejected)))
              (should (= settlements 1))
              (should-not (hermes-dashboard-transport-client-startup-cancel owner))
              ;; A late delivery cannot redeem twice or settle a successor.
              (funcall callback (concat request "\r\n") peer)
              (should (= settlements 1))
              (should (= exchanges (if (memq case '(foreign-host state-suffix)) 0 1)))
              (hermes-test--http-wait (lambda () (not (process-live-p peer))))
              (should (string-match-p
                       (if (memq case '(foreign-host state-suffix))
                           "HTTP/1.1 400 Bad Request" "HTTP/1.1 200 OK")
                       (or received "")))
              (should-not (string-match-p
                           "fixture-state\\|literal[?]code" received))))
        (when (processp peer) (delete-process peer))
        (hermes-dashboard-transport--native-loopback-close server)))))

(ert-deftest hermes-transport-dashboard-native-cancel-closes-lifetime ()
  "Stop and reconnect close native login resources and reject exactly once."
  (dolist (operation '(hermes-dashboard-transport-stop
                       hermes-dashboard-transport-reconnect))
    (let ((client (make-hermes-dashboard-transport-client :refcount 1))
          timer attempted cancelled reason rejections reconnected)
      (cl-letf (((symbol-function 'hermes-dashboard-transport--pkce-pair)
                 (lambda () '(:verifier "verifier" :challenge "challenge")))
                ((symbol-function 'hermes-dashboard-transport--native-state)
                 (lambda () "state"))
                ((symbol-function 'make-network-process)
                 (lambda (&rest args)
                   (funcall (plist-get args :log) 'listener 'child-a "open")
                   (funcall (plist-get args :log) 'listener 'child-b "open")
                   'listener))
                ((symbol-function 'process-contact) (lambda (&rest _) 54321))
                ((symbol-function 'set-process-query-on-exit-flag) #'ignore)
                ((symbol-function 'hermes-dashboard-transport--browse-url) #'ignore)
                ((symbol-function 'run-at-time)
                 (lambda (&rest _args) (setq timer 'login-timer)))
                ((symbol-function 'cancel-timer)
                 (lambda (value)
                   (setq cancelled value)
                   (error "timer teardown failed")))
                ((symbol-function 'process-live-p) (lambda (_process) t))
                ((symbol-function 'delete-process)
                 (lambda (process)
                   (push process attempted)
                   (when (eq process 'child-a)
                     (error "child teardown failed"))))
                ((symbol-function 'hermes-dashboard-transport--reconnect-attempt)
                 (lambda (&rest _) (setq reconnected t))))
        (let* ((setter
                (lambda (expected next)
                  (hermes-dashboard-transport--startup-cancel-setter
                   client expected next)))
               (promise
                (hermes-dashboard-transport--native-login-async
                 "http://dash.example" "oauth" setter))
               (hermes-dashboard-transport-ready-timeout nil))
          (hermes--promise-catch
           promise
           (lambda (value)
             (setq reason value rejections (1+ (or rejections 0)))))
          (funcall operation client)
          (funcall operation client)
          (should (= rejections 1))
          (should (string-match-p "superseded" reason))
          (should (eq cancelled timer))
          (should (equal attempted '(listener child-a child-b)))
          (should (eq reconnected (eq operation
                                      'hermes-dashboard-transport-reconnect)))
          (should-not (hermes-dashboard-transport-client-startup-cancel client)))))))

(ert-deftest hermes-transport-dashboard-reconnect-discards-late-native-stages ()
  "Reconnect makes late status, login, and refresh results inert."
  (dolist (stage '(status login refresh))
    (let ((deferred (hermes--promise-make)) client
          (stored 0) (ticketed 0) (opened 0))
      (cl-letf (((symbol-function 'hermes-dashboard-transport--remote-status-async)
                 (lambda (&rest _)
                   (if (eq stage 'status) deferred
                     (hermes--promise-resolved
                      '((auth_required . t)
                        (auth_providers . ("oauth"))
                        (auth_flows . ("native_pkce")))))))
                ((symbol-function 'hermes-dashboard-transport--native-token-load)
                 (lambda (&rest _)
                   (and (eq stage 'refresh)
                        '(:access-token "old-access"
                          :refresh-token "old-refresh" :expires-at 0))))
                ((symbol-function 'hermes-dashboard-transport--native-login-async)
                 (lambda (&rest _) deferred))
                ((symbol-function 'hermes-dashboard-transport--http-json-async)
                 (lambda (&rest _) deferred))
                ((symbol-function 'hermes-dashboard-transport--native-token-store)
                 (lambda (&rest _) (cl-incf stored)))
                ((symbol-function 'hermes-dashboard-transport--native-ticket-async)
                 (lambda (&rest _)
                   (cl-incf ticketed)
                   (hermes--promise-resolved nil)))
                ((symbol-function 'hermes-dashboard-transport--remote-connect)
                 (lambda (&rest _) (cl-incf opened)))
                ((symbol-function 'hermes-dashboard-transport--reconnect-attempt)
                 #'ignore))
        (setq client
              (hermes-dashboard-transport--start-remote
               :host "dash.example" :port 9119
               :remote-url "http://dash.example" :remote-auth-method 'native))
        (setf (hermes-dashboard-transport-client-refcount client) 1)
        (let ((hermes-dashboard-transport-ready-timeout nil))
          (hermes-dashboard-transport-reconnect client))
        (hermes--promise-resolve
         deferred
         (pcase stage
           ('status '((auth_required . t)
                      (auth_providers . ("oauth"))
                      (auth_flows . ("native_pkce"))))
           ('login '(:access-token "late-access"
                     :refresh-token "late-refresh"))
           ('refresh '(:body ((access_token . "late-access")
                              (refresh_token . "late-refresh"))))))
        (should (= stored ticketed opened 0))))))

(ert-deftest hermes-transport-dashboard-native-pkce-happy-path ()
  "Native PKCE attach stores tokens, mints a ticket, and opens the WS."
  (let* ((base "http://100.64.0.10:9119")
         (access "native-access-token")
         (refresh "native-refresh-token")
         (ticket "native-ticket-secret")
         (store (make-hash-table :test #'equal))
         client requests browsed opened-url events store-owner
         loopback-filter loopback-process)
    (cl-letf (((symbol-function 'hermes-dashboard-transport--native-token-load)
               (lambda (url) (gethash url store)))
              ((symbol-function 'hermes-dashboard-transport--native-token-store)
               (lambda (url tokens &optional owner-current-p)
                 (setq store-owner owner-current-p)
                 (if tokens
                     (puthash url tokens store)
                   (remhash url store))))
              ((symbol-function 'hermes-dashboard-transport--random-bytes)
               (lambda (n) (apply #'unibyte-string (make-list n ?A))))
              ((symbol-function 'hermes-dashboard-transport--browse-url)
               (lambda (url) (setq browsed url)))
              ((symbol-function 'make-network-process)
               (lambda (&rest plist)
                 (setq loopback-filter (plist-get plist :filter))
                 (setq loopback-process
                       (list 'fake-server
                             :service 54321
                             :filter loopback-filter))
                 loopback-process))
              ((symbol-function 'process-contact)
               (lambda (proc &optional key &rest _)
                 (pcase key
                   (:service 54321)
                   (:local '(127 0 0 1 54321))
                   (_ proc))))
              ((symbol-function 'delete-process)
               (lambda (&rest _) (error "close failed")))
              ((symbol-function 'process-send-string)
               (lambda (&rest _) (error "send failed")))
              ((symbol-function 'process-live-p)
               (lambda (_proc) t)))
      (let ((hermes-dashboard-transport-start-mode 'auto)
            (hermes-dashboard-transport-ready-timeout nil)
            (hermes-dashboard-transport-websocket-open-function
             (lambda (url _client)
               (setq opened-url url)
               'fake-websocket))
            (hermes-dashboard-transport-make-process-function
             (lambda (&rest _plist) (error "remote attach must not spawn")))
            (hermes-dashboard-transport-http-request-async-function
             (lambda (url &rest args)
               (push (list :url url
                           :method (plist-get args :method)
                           :headers (plist-get args :headers)
                           :data (plist-get args :data)
                           :cancel-setter (plist-get args :cancel-setter)
                           :cancel-expected (plist-get args :cancel-expected))
                     requests)
               (cond
                ((string-suffix-p "/api/status" url)
                 (hermes--promise-resolved
                  '(:status 200 :headers nil
                    :body ((auth_required . t)
                           (auth_providers . ("oauth"))
                           (auth_flows . ("cookie" "native_pkce"))))))
                ((string-suffix-p "/auth/native/token" url)
                 (hermes--promise-resolved
                  `(:status 200 :headers nil
                    :body ((access_token . ,access)
                           (refresh_token . ,refresh)
                           (expires_at . 4102444800)
                           (provider . "oauth")
                           (user_id . "user-1")))))
                ((string-suffix-p "/api/auth/ws-ticket" url)
                 (hermes--promise-resolved
                  `(:status 200 :headers nil
                    :body ((ticket . ,ticket) (ttl_seconds . 30)))))
                (t (hermes--promise-rejected
                    (format "unexpected request %s" url)))))))
        (setq client
              (hermes-dashboard-transport-start
               :host "100.64.0.10" :port 9119
               :callback (lambda (event) (push event events))))
        (should (stringp browsed))
        (should (string-match-p "/auth/native/authorize" browsed))
        (should (string-match-p "code_challenge_method=S256" browsed))
        (should (string-match-p "redirect_uri=" browsed))
        (should (functionp loopback-filter))
        (let* ((state (and (string-match "state=\\([^&]+\\)" browsed)
                           (url-unhex-string (match-string 1 browsed))))
               (req (format "GET /callback?code=gw-code&state=%s HTTP/1.1\r\nHost: 127.0.0.1:54321\r\n\r\n"
                            (url-hexify-string state))))
          (funcall loopback-filter loopback-process req))
        (setq requests (nreverse requests))
        (should (equal opened-url
                       (format "ws://100.64.0.10:9119/api/ws?ticket=%s" ticket)))
        (let* ((token-req (seq-find (lambda (r)
                                      (string-suffix-p "/auth/native/token"
                                                       (plist-get r :url)))
                                    requests))
               (ticket-req (seq-find (lambda (r)
                                       (string-suffix-p "/api/auth/ws-ticket"
                                                        (plist-get r :url)))
                                     requests))
               (token-body (json-parse-string (plist-get token-req :data)
                                              :object-type 'alist))
               (stored (gethash base store)))
          (should (equal (hermes-transport--get token-body 'code) "gw-code"))
          (should (hermes-transport--get token-body 'code_verifier))
          (should (functionp (plist-get token-req :cancel-setter)))
          (should (functionp (plist-get token-req :cancel-expected)))
          (should (equal (alist-get "Authorization"
                                    (plist-get ticket-req :headers)
                                    nil nil #'equal)
                         (concat "Bearer " access)))
          (should (equal (plist-get stored :access-token) access))
          (should (equal (plist-get stored :refresh-token) refresh))
          (should (functionp store-owner))
          (should (funcall store-owner))
          (should-not (hermes-dashboard-transport-client-startup-cancel client)))
        (let ((visible (format "%S" events)))
          (dolist (secret (list access refresh ticket "gw-code"))
            (should-not (string-match-p (regexp-quote secret) visible)))
          (should (string-match-p "ticket=<redacted>" visible)))))))

(ert-deftest hermes-transport-dashboard-native-pkce-failure-preserves-prior-tokens ()
  "A failed native re-login leaves previously stored tokens untouched."
  (let* ((base "http://100.64.0.10:9119")
         (prior (list :access-token "prior-access"
                      :refresh-token "prior-refresh"
                      :expires-at 1
                      :provider "oauth"
                      :user-id "user-1"))
         (store (make-hash-table :test #'equal))
         browsed reason loopback-filter loopback-process)
    (puthash base prior store)
    (cl-letf (((symbol-function 'hermes-dashboard-transport--native-token-load)
               (lambda (url) (gethash url store)))
              ((symbol-function 'hermes-dashboard-transport--native-token-store)
               (lambda (url tokens)
                 (if tokens
                     (puthash url tokens store)
                   (remhash url store))))
              ((symbol-function 'hermes-dashboard-transport--random-bytes)
               (lambda (n) (apply #'unibyte-string (make-list n ?B))))
              ((symbol-function 'hermes-dashboard-transport--browse-url)
               (lambda (url) (setq browsed url)))
              ((symbol-function 'make-network-process)
               (lambda (&rest plist)
                 (setq loopback-filter (plist-get plist :filter))
                 (setq loopback-process
                       (list 'fake-server :service 54322 :filter loopback-filter))
                 loopback-process))
              ((symbol-function 'process-contact)
               (lambda (proc &optional key &rest _)
                 (pcase key
                   (:service 54322)
                   (:local '(127 0 0 1 54322))
                   (_ proc))))
              ((symbol-function 'delete-process) #'ignore)
              ((symbol-function 'process-send-string) #'ignore)
              ((symbol-function 'process-live-p)
               (lambda (_proc) t)))
      (let ((hermes-dashboard-transport-start-mode 'auto)
            (hermes-dashboard-transport-ready-timeout nil)
            (hermes-dashboard-transport-websocket-open-function
             (lambda (&rest _args) (error "must not open websocket")))
            (hermes-dashboard-transport-make-process-function
             (lambda (&rest _plist) (error "remote attach must not spawn")))
            (hermes-dashboard-transport-http-request-async-function
             (lambda (url &rest _args)
               (cond
                ((string-suffix-p "/api/status" url)
                 (hermes--promise-resolved
                  '(:status 200 :headers nil
                    :body ((auth_required . t)
                           (auth_providers . ("oauth"))
                           (auth_flows . ("cookie" "native_pkce"))))))
                ((string-suffix-p "/auth/native/refresh" url)
                 (hermes--promise-rejected
                  '(hermes-dashboard-http-error "Hermes dashboard request failed at /auth/native/refresh (HTTP 401)" 401)))
                ((string-suffix-p "/auth/native/token" url)
                 (hermes--promise-rejected
                  "Hermes dashboard request failed at /auth/native/token (HTTP 400)"))
                (t (hermes--promise-rejected
                    (format "unexpected request %s" url)))))))
        (let ((client (hermes-dashboard-transport-start
                       :host "100.64.0.10" :port 9119 :callback #'ignore)))
          (should (stringp browsed))
          (let* ((state (and (string-match "state=\\([^&]+\\)" browsed)
                             (url-unhex-string (match-string 1 browsed))))
                 (req (format "GET /callback?code=bad-code&state=%s HTTP/1.1\r\nHost: 127.0.0.1:54322\r\n\r\n"
                              (url-hexify-string state))))
            (funcall loopback-filter loopback-process req))
          (hermes--promise-catch
           (hermes-dashboard-transport-client-ready-promise client)
           (lambda (r) (setq reason r))))
        (should (string-match-p "native\\|/auth/native/token\\|HTTP 400"
                                (format "%s" reason)))
        (should (equal (gethash base store) prior))))))

(defmacro hermes-test--with-native-refresh (&rest body)
  "Run BODY with isolated native credentials and controlled HTTP."
  (declare (indent 0) (debug t))
  `(let* ((base "https://native.example/prefix")
          (hermes-dashboard-transport-url base)
          (hermes-dashboard-transport-remote-auth-method 'native)
          (hermes-dashboard-transport--api-auth nil)
          (hermes-dashboard-transport--native-token-memory
           (make-hash-table :test #'equal))
          (hermes-dashboard-transport--native-refreshes
           (make-hash-table :test #'equal))
          (old (list :access-token "old-access" :refresh-token "old-refresh"
                     :expires-at 4102444800))
          (refresh (hermes--promise-make))
          (refreshes 0) (stores 0) (aborts 0) requests
          (hermes-dashboard-transport-http-request-async-function
           (lambda (url &rest args)
             (cond
              ((string-suffix-p "/api/status" url)
               (hermes--promise-resolved '(:body nil)))
              ((string-suffix-p "/auth/native/refresh" url)
               (cl-incf refreshes)
               (let* ((setter (plist-get args :cancel-setter))
                      (cancel (lambda ()
                                (cl-incf aborts)
                                (hermes--promise-reject refresh "Cancelled"))))
                 (when setter (funcall setter nil cancel))
                 (hermes--promise-finally
                  refresh (lambda ()
                            (when setter (funcall setter cancel nil))))))
              (t (push (cons url args) requests)
                 (hermes--promise-resolved '(:body ((ok . t)))))))))
     (puthash base old hermes-dashboard-transport--native-token-memory)
     (cl-letf (((symbol-function 'hermes-dashboard-transport--native-token-store)
                (lambda (url tokens &optional current-p)
                  (should (or (not current-p) (funcall current-p)))
                  (cl-incf stores)
                  (puthash url tokens
                           hermes-dashboard-transport--native-token-memory))))
       ,@body)))

(defun hermes-test--resolve-native-refresh (promise)
  "Resolve PROMISE with a rotated synthetic credential."
  (hermes--promise-resolve
   promise '(:body ((access_token . "fresh-access")
                    (refresh_token . "fresh-refresh")
                    (expires_at . 4102444800)))))

(ert-deftest hermes-transport-native-browser-ownership-across-refresh ()
  "Real browser acquisition sees live ownership for cached and refreshed auth."
  (require 'hermes-profiles)
  (dolist (slash '(nil t))
    (dolist (kind '(unowned legacy named))
      (dolist (stage '(cached refreshed retired))
        (hermes-test--with-native-refresh
          (let* ((endpoint (concat base (if slash "/" "")))
                 (hermes-instances (and (eq kind 'named) (list (cons "alpha" endpoint))))
                 (hermes-dashboard-transport-url endpoint)
                 (hermes-dashboard-transport-start-mode 'remote)
                 (hermes-dashboard-transport--clients (make-hash-table :test #'equal))
                 (client (make-hermes-dashboard-transport-client
                          :base-url base :endpoint-key base :ready-p t :refcount 1)))
            (puthash base client hermes-dashboard-transport--clients)
            ;; Populate actual native auth, then force rotation if requested.
            (should (eq (hermes--promise-state
                         (hermes-dashboard-transport-api-auth-async)) 'resolved))
            (unless (eq stage 'cached) (setf (plist-get old :expires-at) 1))
            (with-temp-buffer
              (hermes-profiles-mode)
              (setq hermes-instance (unless (eq kind 'unowned) (hermes-instance-resolve)))
              (setq tabulated-list-entries '(("row/a" ["row/a" "" "" "" "" ""])))
              (tabulated-list-print) (goto-char (point-min))
              (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
                (hermes-profiles-delete))
              (unless (eq stage 'cached)
                (should (= refreshes 1))
                (should-not requests)
                (when (eq stage 'retired)
                  (if (eq kind 'named)
                      (setq hermes-instance '("beta" . "https://other.invalid"))
                    (setq hermes-dashboard-transport-url "https://other.invalid")))
                (with-temp-buffer (hermes-test--resolve-native-refresh refresh)))
              (let ((writes (seq-filter (lambda (r) (equal (plist-get (cdr r) :method) "DELETE")) requests)))
                (should (= (length writes) (if (eq stage 'retired) 0 1)))
                (unless (eq stage 'retired)
                  (should (equal (caar writes) (concat base "/api/profiles/row%2Fa")))
                  (should (equal (cdr (assoc "Authorization" (plist-get (cdar writes) :headers)))
                                 (if (eq stage 'cached) "Bearer old-access" "Bearer fresh-access")))))
              (should (= stores (if (eq stage 'refreshed) 1 0)))
              (should (= (hermes-dashboard-transport-client-refcount client) 1))
              (should-not hermes-browser--owned-cleanup))))))))

(ert-deftest hermes-transport-native-cache-expiry-before-write ()
  "Cached native auth expires before the next write dispatch."
  (hermes-test--with-native-refresh
    (hermes-dashboard-transport-api-auth-async)
    (setf (plist-get old :expires-at) 1)
    (let ((write (hermes-dashboard-transport-api-request-async
                  "PUT" "/api/example" :body '((value . 1)))))
      (should (= refreshes 1))
      (should-not requests)
      (hermes-test--resolve-native-refresh refresh)
      (should (eq (hermes--promise-state write) 'resolved))
      (should (= (length requests) 1))
      (should (equal (caar requests) (concat base "/api/example")))
      (should (equal (cdr (assoc "Authorization"
                                (plist-get (cdar requests) :headers)))
                     "Bearer fresh-access")))))

(ert-deftest hermes-transport-native-rejected-write-explicit-retry ()
  "Reject once, then refresh for an explicit retry; never replay the write."
  (hermes-test--with-native-refresh
    (let ((http hermes-dashboard-transport-http-request-async-function)
          (attempts 0))
      (setq hermes-dashboard-transport-http-request-async-function
            (lambda (url &rest args)
              (if (and (equal (plist-get args :method) "PUT")
                       (= (cl-incf attempts) 1))
                  (hermes--promise-rejected
                   '(hermes-dashboard-http-error "Hermes dashboard request failed at x (HTTP 401)" 401))
                (apply http url args))))
      (should (eq (hermes--promise-state
                   (hermes-dashboard-transport-api-request-async
                    "PUT" "/api/example")) 'rejected))
      (should (= attempts 1))
      (let ((retry (hermes-dashboard-transport-api-request-async
                    "PUT" "/api/example")))
        (should (= refreshes 1))
        (should (= attempts 1))
        (hermes-test--resolve-native-refresh refresh)
        (should (eq (hermes--promise-state retry) 'resolved))
        (should (= attempts 2))))))

(ert-deftest hermes-transport-native-refresh-shared-rest-websocket ()
  "REST readers and reconnect share rotation; cancelled waiters stay local."
  (hermes-test--with-native-refresh
    (setf (plist-get old :expires-at) 1)
    (let* ((current t) cancel
           (ws (hermes-dashboard-transport--remote-native-auth-async
                "native.example" 443 base nil nil nil
                (lambda (expected next)
                  (when (eq cancel expected) (setq cancel next) t))
                (lambda () current)))
           (read (hermes-dashboard-transport-api-request-async
                  "GET" "/api/example"))
           (write (hermes-dashboard-transport-api-request-async
                   "PUT" "/api/example")))
      (should (= refreshes 1))
      (setq current nil)
      (funcall cancel)
      (should (= aborts 0))
      (should (eq (hermes--promise-state ws) 'rejected))
      (hermes-test--resolve-native-refresh refresh)
      (should (eq (hermes--promise-state read) 'resolved))
      (should (eq (hermes--promise-state write) 'resolved))
      (should (= stores 1))
      (should (= (length requests) 2)))))

(ert-deftest hermes-transport-native-refresh-retired-write ()
  "Retired REST owners neither store refresh results nor dispatch writes."
  (hermes-test--with-native-refresh
    (setf (plist-get old :expires-at) 1)
    (let* ((current t)
           (write (hermes-dashboard-transport-api-request-async
                   "PUT" "/api/example" :current-p (lambda () current))))
      (setq current nil)
      (hermes-test--resolve-native-refresh refresh)
      (should (eq (hermes--promise-state write) 'rejected))
      (should (= stores 0))
      (should-not requests))))

(ert-deftest hermes-transport-native-refresh-preserves-successor ()
  "A new credential generation wins over a delayed refresh."
  (hermes-test--with-native-refresh
    (setf (plist-get old :expires-at) 1)
    (let ((write (hermes-dashboard-transport-api-request-async
                  "PUT" "/api/example"))
          (successor (list :access-token "other-access"
                           :refresh-token "other-refresh"
                           :expires-at 4102444800)))
      (puthash base successor hermes-dashboard-transport--native-token-memory)
      (hermes-test--resolve-native-refresh refresh)
      (should (eq (hermes--promise-state write) 'rejected))
      (should (= stores 0))
      (should-not requests)
      (should (eq (gethash base hermes-dashboard-transport--native-token-memory)
                  successor)))))

(ert-deftest hermes-transport-native-refresh-preserves-successor-operation ()
  "A replaced refresh operation cannot store or retire its successor."
  (hermes-test--with-native-refresh
    (let* ((waiter (hermes-dashboard-transport--native-refresh-async base old))
           (key (hermes-dashboard-transport--native-token-memory-key base))
           (successor (list :tokens old :promise (hermes--promise-make)
                            :waiters (list (lambda () t)) :cancel nil)))
      (puthash key successor hermes-dashboard-transport--native-refreshes)
      (hermes-test--resolve-native-refresh refresh)
      (should (eq (hermes--promise-state waiter) 'rejected))
      (should (= stores 0))
      (should (eq old (gethash key hermes-dashboard-transport--native-token-memory)))
      (should (eq successor (gethash key hermes-dashboard-transport--native-refreshes)))
      (should (eq (hermes--promise-state (plist-get successor :promise)) 'pending)))))

(ert-deftest hermes-transport-native-refresh-missing-access-keeps-old-tokens ()
  "A refresh without an access token preserves credentials and permits retry."
  (dolist (body '(nil ((refresh_token . "new-refresh")) ((access_token . ""))))
    (hermes-test--with-native-refresh
      (let ((waiter (hermes-dashboard-transport--native-refresh-async base old)))
        (hermes--promise-resolve refresh (list :body body))
        (should (eq (hermes--promise-state waiter) 'rejected))
        (should (= stores 0))
        (should (eq old (hermes-dashboard-transport--native-token-load base)))
        (should (zerop (hash-table-count hermes-dashboard-transport--native-refreshes))))
      (setq refresh (hermes--promise-make))
      (let ((retry (hermes-dashboard-transport--native-refresh-async base old)))
        (hermes--promise-resolve refresh '(:body ((access_token . "new-access"))))
        (should (eq (hermes--promise-state retry) 'resolved))
        (should (= stores 1))
        (should (equal (plist-get (hermes-dashboard-transport--native-token-load base)
                                 :refresh-token)
                       "old-refresh"))))))

(ert-deftest hermes-transport-native-refresh-failure-allows-explicit-attempt ()
  "A failed shared refresh settles all waiters and releases its owner."
  (hermes-test--with-native-refresh
    (setf (plist-get old :expires-at) 1)
    (let ((a (hermes-dashboard-transport-api-request-async "GET" "/api/a"))
          (b (hermes-dashboard-transport-api-request-async "GET" "/api/b")))
      (should (= refreshes 1))
      (hermes--promise-reject refresh "Network unavailable")
      (should (eq (hermes--promise-state a) 'rejected))
      (should (eq (hermes--promise-state b) 'rejected))
      (setq refresh (hermes--promise-make))
      (hermes-dashboard-transport-api-request-async "GET" "/api/c")
      (should (= refreshes 2))
      (hermes-test--resolve-native-refresh refresh)
      (should (= stores 1))
      (should (= (length requests) 1)))))

(ert-deftest hermes-transport-native-refresh-reconnect-and-rest ()
  "A real reconnect and REST consumers all receive one rotation."
  (hermes-test--with-native-refresh
    (setf (plist-get old :expires-at) 1)
    (let* ((client (make-hermes-dashboard-transport-client
                    :host "native.example" :port 443 :base-url base
                    :auth-method 'native :refcount 1 :reconnecting-p t))
           (http hermes-dashboard-transport-http-request-async-function)
           opened)
      (setq hermes-dashboard-transport-http-request-async-function
            (lambda (url &rest args)
              (if (string-suffix-p "/api/auth/ws-ticket" url)
                  (progn
                    (push (cons url args) requests)
                    (hermes--promise-resolved
                     '(:body ((ticket . "fresh-ticket")))))
                (apply http url args))))
      (cl-letf (((symbol-function 'hermes-dashboard-transport--open-owned-websocket)
                 (lambda (_client url _generation) (setq opened url))))
        (hermes-dashboard-transport--reconnect-attempt client 0)
        (let ((read (hermes-dashboard-transport-api-request-async
                     "GET" "/api/example"))
              (write (hermes-dashboard-transport-api-request-async
                      "PUT" "/api/example")))
          (should (= refreshes 1))
          (should-not requests)
          (hermes-test--resolve-native-refresh refresh)
          (should (eq (hermes--promise-state read) 'resolved))
          (should (eq (hermes--promise-state write) 'resolved))
          (should (= stores 1))
          (should (= (length requests) 3))
          (should (string-suffix-p "?ticket=fresh-ticket" opened))
          (dolist (request requests)
            (should (equal (cdr (assoc "Authorization"
                                      (plist-get (cdr request) :headers)))
                           "Bearer fresh-access"))))))))

(ert-deftest hermes-transport-native-refresh-retired-and-current-writes ()
  "One retired mutation does not prevent another current consumer's refresh."
  (hermes-test--with-native-refresh
    (setf (plist-get old :expires-at) 1)
    (let* ((current t)
           (retired (hermes-dashboard-transport-api-request-async
                     "PUT" "/api/old" :current-p (lambda () current)))
           (live (hermes-dashboard-transport-api-request-async
                  "PUT" "/api/live")))
      (setq current nil)
      (hermes-test--resolve-native-refresh refresh)
      (should (eq (hermes--promise-state retired) 'rejected))
      (should (eq (hermes--promise-state live) 'resolved))
      (should (= refreshes stores 1))
      (should (= (length requests) 1))
      (should (string-suffix-p "/api/live" (caar requests))))))

(ert-deftest hermes-transport-native-late-rejection-preserves-successor ()
  "A rejected old bearer cannot invalidate a newer cached credential."
  (hermes-test--with-native-refresh
    (let* ((pending (hermes--promise-make))
           (http hermes-dashboard-transport-http-request-async-function))
      (setq hermes-dashboard-transport-http-request-async-function
            (lambda (url &rest args)
              (if (equal (plist-get args :method) "PUT") pending
                (apply http url args))))
      (hermes-dashboard-transport-api-request-async "PUT" "/api/example")
      (let ((next (list :access-token "other-access"
                        :refresh-token "other-refresh"
                        :expires-at 4102444800)))
        (puthash base next hermes-dashboard-transport--native-token-memory)
        (hermes-dashboard-transport-api-auth-async t)
        (let ((auth hermes-dashboard-transport--api-auth))
          (hermes--promise-reject
           pending '(hermes-dashboard-http-error "Hermes dashboard request failed at x (HTTP 401)" 401))
          (should (eq auth hermes-dashboard-transport--api-auth))
          (should (= (plist-get next :expires-at) 4102444800))
          (should (= refreshes 0)))))))

(ert-deftest hermes-transport-native-late-refresh-rejection-preserves-successor ()
  "A rejected superseded refresh cannot authorize a new interactive login."
  (hermes-test--with-native-refresh
    (setf (plist-get old :expires-at) 1)
    (let ((logins 0))
      (cl-letf (((symbol-function 'hermes-dashboard-transport--native-login-and-store-async)
                 (lambda (&rest _)
                   (cl-incf logins)
                   (hermes--promise-rejected "Unexpected login"))))
        (let ((request (hermes-dashboard-transport--native-ensure-tokens-async
                        base nil nil t))
              (next (list :access-token "other-access"
                          :refresh-token "other-refresh"
                          :expires-at 4102444800)))
          (puthash base next hermes-dashboard-transport--native-token-memory)
          (hermes--promise-reject
           refresh '(hermes-dashboard-http-error "Refresh rejected" 401))
          (should (eq (hermes--promise-state request) 'rejected))
          (should (= logins 0))
          (should (= stores 0))
          (should (eq next (gethash base hermes-dashboard-transport--native-token-memory))))))))

(ert-deftest hermes-transport-native-denied-write-keeps-credentials ()
  "Authorization denial neither refreshes nor invalidates native credentials."
  (hermes-test--with-native-refresh
    (hermes-dashboard-transport-api-auth-async)
    (let ((auth hermes-dashboard-transport--api-auth)
          (hermes-dashboard-transport-http-request-async-function
           (lambda (&rest _)
             (hermes--promise-rejected
              '(hermes-dashboard-http-error "Hermes dashboard request failed at x (HTTP 403)" 403)))))
      (should (eq (hermes--promise-state
                   (hermes-dashboard-transport-api-request-async
                    "PUT" "/api/example")) 'rejected))
      (should (eq auth hermes-dashboard-transport--api-auth))
      (should (= (plist-get old :expires-at) 4102444800))
      (should (= refreshes 0)))))

(ert-deftest hermes-transport-native-refresh-signalled-start-releases-owner ()
  "A signalling HTTP seam cannot strand a shared refresh entry."
  (hermes-test--with-native-refresh
    (setf (plist-get old :expires-at) 1)
    (let ((http hermes-dashboard-transport-http-request-async-function))
      (setq hermes-dashboard-transport-http-request-async-function
            (lambda (&rest _) (error "Request startup failed")))
      (should (eq (hermes--promise-state
                   (hermes-dashboard-transport--native-ensure-tokens-async base))
                  'rejected))
      (setq hermes-dashboard-transport-http-request-async-function http)
      (let ((retry (hermes-dashboard-transport--native-ensure-tokens-async base)))
        (should (= refreshes 1))
        (hermes-test--resolve-native-refresh refresh)
        (should (eq (hermes--promise-state retry) 'resolved))))))

(ert-deftest hermes-transport-dashboard-native-refresh-preserves-refresh-token ()
  "Access-only refresh responses keep the prior refresh credential."
  (let* ((prior (list :access-token "old-access"
                      :refresh-token "keep-refresh"
                      :expires-at 1
                      :provider "oauth"
                      :user-id "user-1"))
         (next nil))
    (setq next
          (hermes-dashboard-transport--native-token-plist
           '((access_token . "new-access")
             (expires_at . 4102444800)
             (provider . "oauth")
             (user_id . "user-1"))
           prior))
    (should (equal (plist-get next :access-token) "new-access"))
    (should (equal (plist-get next :refresh-token) "keep-refresh"))))

(ert-deftest hermes-transport-dashboard-native-token-store-restores-prior-on-failure ()
  "A failed durable write restores the previous native token set."
  (let* ((base "http://100.64.0.10:9119")
         (prior (list :access-token "prior-access"
                      :refresh-token "prior-refresh"
                      :expires-at 4102444800
                      :provider "oauth"
                      :user-id "user-1"))
         (fresh (list :access-token "fresh-access"
                      :refresh-token "fresh-refresh"
                      :expires-at 4102444800
                      :provider "oauth"
                      :user-id "user-1"))
         (writes 0)
         (restored nil))
    (clrhash hermes-dashboard-transport--native-token-memory)
    (puthash (hermes-dashboard-transport--native-token-memory-key base)
             prior
             hermes-dashboard-transport--native-token-memory)
    (cl-letf (((symbol-function
                'hermes-dashboard-transport--require-auth-source)
               #'ignore)
              ((symbol-function
                'hermes-dashboard-transport--native-token-load-disk)
               (lambda (_url) prior))
              ((symbol-function
                'hermes-dashboard-transport--native-token-delete-disk)
               #'ignore)
              ((symbol-function
                'hermes-dashboard-transport--native-token-write-disk)
               (lambda (_url tokens)
                 (setq writes (1+ writes))
                 (setq restored tokens)
                 (if (= writes 1)
                     nil
                   t))))
      (should-error
       (hermes-dashboard-transport--native-token-store base fresh))
      (should (equal (gethash
                      (hermes-dashboard-transport--native-token-memory-key base)
                      hermes-dashboard-transport--native-token-memory)
                     prior))
      (should (equal restored prior)))))

(ert-deftest hermes-transport-dashboard-native-token-codec-is-netrc-safe ()
  "Native tokens use netrc-safe encoding while legacy JSON stays readable."
  (let* ((tokens '(:access-token "access" :refresh-token "refresh"
                   :expires-at 42 :provider "oauth" :user-id "user"))
         (encoded (hermes-dashboard-transport--native-token-encode tokens))
         (legacy (json-serialize
                  '((access_token . "access") (refresh_token . "refresh")
                    (expires_at . 42) (provider . "oauth") (user_id . "user")))))
    (should (string-prefix-p
             hermes-dashboard-transport--native-token-prefix encoded))
    (should-not (string-match-p "[[:space:]\"'\\\\]" encoded))
    (should (equal (hermes-dashboard-transport--native-token-decode encoded)
                   tokens))
    (should (equal (hermes-dashboard-transport--native-token-decode legacy)
                   tokens))))

(ert-deftest hermes-transport-dashboard-native-store-stale-owner-is-read-only ()
  "An initially stale owner cannot touch existing native credentials."
  (let* ((base "http://dash.example")
         (key (hermes-dashboard-transport--native-token-memory-key base))
         (prior-memory '(:access-token "memory" :refresh-token ""))
         (prior-file "machine prior.test login keep port api password safe\n")
         (auth-file (make-temp-file "hermes-native-auth-" nil nil prior-file))
         (auth-sources (list auth-file))
         (delete-fn (symbol-function
                     'hermes-dashboard-transport--native-token-delete-disk))
         (write-fn (symbol-function
                    'hermes-dashboard-transport--native-token-write-disk))
         deletes writes reason)
    (unwind-protect
        (progn
          (puthash key prior-memory
                   hermes-dashboard-transport--native-token-memory)
          (cl-letf (((symbol-function
                      'hermes-dashboard-transport--native-token-delete-disk)
                     (lambda (&rest args)
                       (cl-incf deletes)
                       (apply delete-fn args)))
                    ((symbol-function
                      'hermes-dashboard-transport--native-token-write-disk)
                     (lambda (&rest args)
                       (cl-incf writes)
                       (apply write-fn args))))
            (condition-case err
                (hermes-dashboard-transport--native-token-store
                 base '(:access-token "stale") (lambda () nil))
              (error (setq reason (error-message-string err)))))
          (should (string-match-p "superseded" reason))
          (should-not deletes)
          (should-not writes)
          (should (eq (gethash key hermes-dashboard-transport--native-token-memory)
                      prior-memory))
          (with-temp-buffer
            (insert-file-contents auth-file)
            (should (equal (buffer-string) prior-file))))
      (remhash key hermes-dashboard-transport--native-token-memory)
      (when (file-exists-p auth-file)
        (delete-file auth-file)))))

(ert-deftest hermes-transport-dashboard-native-save-reentry-restores-stale-owner ()
  "A stale owner rolls back a real recursive auth-source save."
  (let* ((base "http://dash.example")
         (key (hermes-dashboard-transport--native-token-memory-key base))
         (prior-memory '(:access-token "memory-prior" :refresh-token ""
                         :expires-at 1 :provider "oauth" :user-id "memory"))
         (prior-disk '(:access-token "disk-prior" :refresh-token "disk-refresh"
                       :expires-at 2 :provider "oauth" :user-id "disk"))
         (fresh '(:access-token "stale-fresh" :refresh-token "stale-refresh"
                  :expires-at 4102444800 :provider "oauth" :user-id "fresh"))
         (successor '(:access-token "successor" :refresh-token "successor-refresh"
                      :expires-at 4102444800 :provider "oauth" :user-id "next"))
         (host (car (hermes-dashboard-transport--auth-source-hosts base)))
         (prior-file
          (format "machine %s login %s port %s password '%s'\n"
                  host hermes-dashboard-transport--native-auth-user
                  hermes-dashboard-transport--native-auth-port
                  (hermes-dashboard-transport--native-token-encode prior-disk)))
         (auth-file (make-temp-file "hermes-native-auth-" nil nil prior-file))
         (current t)
         nested-reason outer-reason prompts)
    (unwind-protect
        (let ((auth-sources (list auth-file))
              (auth-source-save-behavior 'ask)
              (auth-source-do-cache nil)
              (auth-source-netrc-cache nil))
          (clrhash hermes-dashboard-transport--native-token-memory)
          (puthash key prior-memory
                   hermes-dashboard-transport--native-token-memory)
          (cl-letf (((symbol-function 'auth-source-read-char-choice)
                     (lambda (&rest _)
                       (setq prompts (1+ (or prompts 0)))
                       (when (= prompts 1)
                         (setq current nil)
                         (condition-case err
                             (hermes-dashboard-transport--native-token-store
                              base successor (lambda () t))
                           (error
                            (setq nested-reason (error-message-string err)))))
                       ?y)))
            (condition-case err
                (hermes-dashboard-transport--native-token-store
                 base fresh (lambda () current))
              (error (setq outer-reason (error-message-string err)))))
          (should (= prompts 1))
          (should (string-match-p "already in progress" nested-reason))
          (should (string-match-p "superseded" outer-reason))
          (should (eq (gethash key hermes-dashboard-transport--native-token-memory)
                      prior-memory))
          (let ((loaded
                 (hermes-dashboard-transport--native-token-load-disk base)))
            (should (equal loaded prior-disk))
            (should-not (equal loaded fresh)))
          (with-temp-buffer
            (insert-file-contents auth-file)
            (dolist (tokens (list fresh successor))
              (should-not
               (search-forward
                (hermes-dashboard-transport--native-token-encode tokens)
                nil t)))))
      (clrhash hermes-dashboard-transport--native-token-memory)
      (when (fboundp 'auth-source-forget-all-cached)
        (auth-source-forget-all-cached))
      (when (file-exists-p auth-file)
        (delete-file auth-file)))))

(ert-deftest hermes-transport-dashboard-native-save-quit-restores-prior ()
  "Quitting a real auth-source save restores the exact prior native state."
  (let* ((base "http://dash.example")
         (key (hermes-dashboard-transport--native-token-memory-key base))
         (prior-memory '(:access-token "memory-prior" :refresh-token ""
                         :expires-at 1 :provider "oauth" :user-id "memory"))
         (prior-disk '(:access-token "disk-prior" :refresh-token "disk-refresh"
                       :expires-at 2 :provider "oauth" :user-id "disk"))
         (fresh '(:access-token "fresh" :refresh-token "fresh-refresh"
                  :expires-at 4102444800 :provider "oauth" :user-id "fresh"))
         (host (car (hermes-dashboard-transport--auth-source-hosts base)))
         (prior-file
          (format "machine %s login %s port %s password '%s'\n"
                  host hermes-dashboard-transport--native-auth-user
                  hermes-dashboard-transport--native-auth-port
                  (hermes-dashboard-transport--native-token-encode prior-disk)))
         (auth-file (make-temp-file "hermes-native-auth-" nil nil prior-file))
         (quit-data (list "save-confirmation"))
         caught prompts)
    (unwind-protect
        (let ((auth-sources (list auth-file))
              (auth-source-save-behavior 'ask)
              (auth-source-do-cache nil)
              (auth-source-netrc-cache nil))
          (clrhash hermes-dashboard-transport--native-token-memory)
          (puthash key prior-memory
                   hermes-dashboard-transport--native-token-memory)
          (cl-letf (((symbol-function 'auth-source-read-char-choice)
                     (lambda (&rest _)
                       (setq prompts (1+ (or prompts 0)))
                       (signal 'quit quit-data))))
            (condition-case err
                (hermes-dashboard-transport--native-token-store base fresh)
              (quit (setq caught err))))
          (should (= prompts 1))
          (should (equal caught (cons 'quit quit-data)))
          (should (eq (gethash key hermes-dashboard-transport--native-token-memory)
                      prior-memory))
          (let ((loaded
                 (hermes-dashboard-transport--native-token-load-disk base)))
            (should (equal loaded prior-disk))
            (should-not (equal loaded fresh)))
          (with-temp-buffer
            (insert-file-contents auth-file)
            (should-not
             (search-forward
              (hermes-dashboard-transport--native-token-encode fresh)
              nil t))))
      (clrhash hermes-dashboard-transport--native-token-memory)
      (when (fboundp 'auth-source-forget-all-cached)
        (auth-source-forget-all-cached))
      (when (file-exists-p auth-file)
        (delete-file auth-file)))))

(ert-deftest hermes-transport-dashboard-native-rollback-verifies-metadata ()
  "Rollback rejects stale durable metadata with matching token strings."
  (let* ((base "http://dash.example")
         (key (hermes-dashboard-transport--native-token-memory-key base))
         (prior-memory '(:access-token "memory" :refresh-token ""))
         (prior '(:access-token "same" :refresh-token "same-r"
                  :expires-at 1 :provider "old" :user-id "old-user"))
         (fresh '(:access-token "same" :refresh-token "same-r"
                  :expires-at 2 :provider "new" :user-id "new-user"))
         (file (make-temp-file "hermes-native-auth-"))
         (auth-sources (list file)) (auth-source-save-behavior t)
         (auth-source-do-cache nil) (auth-source-netrc-cache nil)
         (search-fn (symbol-function 'auth-source-search))
         (delete-fn (symbol-function
                     'hermes-dashboard-transport--native-token-delete-disk))
         rollback (checks 0) (rollback-deletes 0) reason)
    (unwind-protect
        (progn
          (hermes-dashboard-transport--native-token-write-disk base prior)
          (puthash key prior-memory
                   hermes-dashboard-transport--native-token-memory)
          (cl-letf (((symbol-function 'auth-source-search)
                     (lambda (&rest args)
                       (if (and rollback (plist-get args :create))
                           (list (list :save-function (lambda () t)))
                         (apply search-fn args))))
                    ((symbol-function
                      'hermes-dashboard-transport--native-token-delete-disk)
                     (lambda (&rest args)
                       (if (and rollback (= (cl-incf rollback-deletes) 1))
                           nil
                         (apply delete-fn args)))))
            (condition-case err
                (hermes-dashboard-transport--native-token-store
                 base fresh
                 (lambda ()
                   (setq checks (1+ (or checks 0)))
                   (when (= checks 3) (setq rollback t))
                   (< checks 3)))
              (error (setq reason (error-message-string err)))))
          (should (equal reason
                         "Native token persistence failed and durable rollback failed"))
          (should (= rollback-deletes 2))
          (should (eq (gethash key hermes-dashboard-transport--native-token-memory)
                      prior-memory))
          (should-not (hermes-dashboard-transport--native-token-load-disk base)))
      (remhash key hermes-dashboard-transport--native-token-memory)
      (when (file-exists-p file) (delete-file file)))))

(ert-deftest hermes-transport-dashboard-native-token-store-cleans-failed-first-write ()
  "A failed first durable write leaves no native token behind."
  (let* ((prior "machine unrelated.test login keep port api password safe\n")
         (auth-file (make-temp-file "hermes-native-auth-" nil nil prior)))
    (unwind-protect
        (let* ((base "http://100.64.0.10:9119")
               (fresh (list :access-token "fresh-access"
                            :refresh-token "fresh-refresh"
                            :expires-at 4102444800
                            :provider "oauth"
                            :user-id "user-1"))
               (auth-sources (list auth-file))
               (auth-source-save-behavior t)
               (auth-source-do-cache nil)
               (auth-source-netrc-cache nil)
               (loads 0)
               persisted-before-failure
               reason)
          (clrhash hermes-dashboard-transport--native-token-memory)
          (cl-letf (((symbol-function
                     'hermes-dashboard-transport--native-token-load-disk)
                    (lambda (_url)
                      (setq loads (1+ loads))
                      (when (= loads 2)
                        (with-temp-buffer
                          (insert-file-contents auth-file)
                          (setq persisted-before-failure
                                (not (equal (buffer-string) prior)))))
                      nil)))
            (condition-case err
                (hermes-dashboard-transport--native-token-store base fresh)
              (error (setq reason (error-message-string err)))))
          (should (equal reason "Native token store verification failed"))
          (should persisted-before-failure)
          (should-not
           (gethash (hermes-dashboard-transport--native-token-memory-key base)
                    hermes-dashboard-transport--native-token-memory))
          (with-temp-buffer
            (insert-file-contents auth-file)
            (should (equal (buffer-string) prior))))
      (when (fboundp 'auth-source-forget-all-cached)
        (auth-source-forget-all-cached))
      (when (file-exists-p auth-file)
        (delete-file auth-file)))))

(ert-deftest hermes-transport-dashboard-redacts-websocket-process-name ()
  (let* ((token-url "ws://127.0.0.1:4567/api/ws?token=secret-token")
         (safe-url "ws://127.0.0.1:4567/api/ws?token=<redacted>")
         (token-name (format "websocket to %s" token-url))
         process-name websocket-url)
    (cl-letf (((symbol-function 'make-network-process)
               (lambda (&rest plist)
                 (setq process-name (plist-get plist :name))
                 'fake-process))
              ((symbol-function 'websocket-inner-create)
               (lambda (&rest plist)
                 (setq websocket-url (plist-get plist :url))
                 'fake-websocket)))
      (should (eq (hermes-dashboard-transport--call-with-redacted-websocket-state
                   token-url safe-url
                   (lambda ()
                     (let ((conn (make-network-process
                                  :name token-name
                                  :buffer nil
                                  :host "127.0.0.1"
                                  :service 4567)))
                       (funcall (symbol-function 'websocket-inner-create) :conn conn :url token-url))))
                  'fake-websocket)))
    (should (equal process-name (format "websocket to %s" safe-url)))
    (should (equal websocket-url safe-url))
    (should-not (string-match-p "secret-token" process-name))
    (should-not (string-match-p "secret-token" websocket-url))))

(ert-deftest hermes-transport-dashboard-redacts-ticket-websocket-name ()
  (let* ((ticket-url "wss://dash.example/hermes/api/ws?ticket=ticket-secret")
         (safe-url "wss://dash.example/hermes/api/ws?ticket=<redacted>")
         (ticket-name (format "websocket to %s" ticket-url))
         process-name websocket-url)
    (cl-letf (((symbol-function 'make-network-process)
               (lambda (&rest plist)
                 (setq process-name (plist-get plist :name))
                 'fake-process))
              ((symbol-function 'websocket-inner-create)
               (lambda (&rest plist)
                 (setq websocket-url (plist-get plist :url))
                 'fake-websocket)))
      (should (eq (hermes-dashboard-transport--call-with-redacted-websocket-state
                   ticket-url safe-url
                   (lambda ()
                     (let ((conn (make-network-process
                                  :name ticket-name
                                  :buffer nil
                                  :host "dash.example"
                                  :service 443)))
                       (funcall (symbol-function 'websocket-inner-create) :conn conn :url ticket-url))))
                  'fake-websocket)))
    (should (equal process-name (format "websocket to %s" safe-url)))
    (should (equal websocket-url safe-url))
    (should-not (string-match-p "ticket-secret" process-name))
    (should-not (string-match-p "ticket-secret" websocket-url))))

(ert-deftest hermes-transport-dashboard-close-marks-client-not-live ()
  (let (on-close events rejected)
    (cl-letf (((symbol-function 'hermes-dashboard-transport--require-websocket)
               #'ignore)
              ((symbol-function 'websocket-open)
               (lambda (_url &rest args)
                 (setq on-close (plist-get args :on-close))
                 'fake-websocket)))
      (let* ((pending (make-hash-table :test #'equal))
             (client (make-hermes-dashboard-transport-client
                      :host "127.0.0.1"
                      :port 4567
                      :token "secret-token"
                      :websocket 'fake-websocket
                      :ready-p t
                      :pending pending
                      :callback (lambda (event) (push event events)))))
        (puthash "req-1"
                 (list :method "prompt.submit"
                       :reject (lambda (message) (setq rejected message)))
                 pending)
        (should (eq (hermes-dashboard-transport--default-websocket-open
                     "ws://127.0.0.1:4567/api/ws?token=secret-token"
                     client)
                    'fake-websocket))
        (should (functionp on-close))
        (funcall on-close 'fake-websocket)
        (should-not (hermes-dashboard-transport-client-websocket client))
        (should-not (hermes-dashboard-transport-client-ready-p client))
        (should (= (hash-table-count
                    (hermes-dashboard-transport-client-pending client))
                   0))
        (should (string-match-p "closed" rejected))
        (should (equal (plist-get (car events) :status) "closed"))))))

(ert-deftest hermes-transport-dashboard-error-marks-client-not-live ()
  (let (on-error events rejected)
    (cl-letf (((symbol-function 'hermes-dashboard-transport--require-websocket)
               #'ignore)
              ((symbol-function 'websocket-open)
               (lambda (_url &rest args)
                 (setq on-error (plist-get args :on-error))
                 'fake-websocket)))
      (let* ((pending (make-hash-table :test #'equal))
             (client (make-hermes-dashboard-transport-client
                      :host "127.0.0.1"
                      :port 4567
                      :token "secret-token"
                      :websocket 'fake-websocket
                      :ready-p t
                      :pending pending
                      :callback (lambda (event) (push event events)))))
        (puthash "req-1"
                 (list :method "prompt.submit"
                       :reject (lambda (message) (setq rejected message)))
                 pending)
        (should (eq (hermes-dashboard-transport--default-websocket-open
                     "ws://127.0.0.1:4567/api/ws?token=secret-token"
                     client)
                    'fake-websocket))
        (should (functionp on-error))
        (funcall on-error 'fake-websocket 'error "socket died secret-token")
        (should-not (hermes-dashboard-transport-client-websocket client))
        (should-not (hermes-dashboard-transport-client-ready-p client))
        (should (= (hash-table-count
                    (hermes-dashboard-transport-client-pending client))
                   0))
        (should (string-match-p "Hermes dashboard WebSocket error" rejected))
        (should (string-match-p "<redacted>" rejected))
        (should-not (string-match-p "secret-token" rejected))
        (should (equal (plist-get (car events) :type) 'status))
        (should (equal (plist-get (car events) :status) "closed"))
        (should (string-match-p "<redacted>"
                                (plist-get (car events) :content)))
        (should-not (string-match-p "secret-token"
                                    (plist-get (car events) :content)))))))

(ert-deftest hermes-transport-dashboard-close-rejects-pending-requests ()
  (let (on-close rejects events)
    (cl-letf (((symbol-function 'hermes-dashboard-transport--require-websocket)
               #'ignore)
              ((symbol-function 'websocket-open)
               (lambda (_url &rest args)
                 (setq on-close (plist-get args :on-close))
                 'fake-websocket)))
      (let ((client (make-hermes-dashboard-transport-client
                     :host "127.0.0.1"
                     :port 4567
                     :token "secret-token"
                     :websocket 'fake-websocket
                     :ready-p t
                     :pending (make-hash-table :test #'equal)
                     :callback (lambda (event) (push event events)))))
        (hermes-dashboard-transport--default-websocket-open
         "ws://127.0.0.1:4567/api/ws?token=secret-token" client)
        (let ((hermes-dashboard-transport-websocket-send-function #'ignore))
          (hermes-dashboard-transport-command-dispatch
           client "queue" "next"
           :reject (lambda (message)
                     (push (cons 'control message) rejects)))
          (hermes-dashboard-transport-approval-respond
           client :choice "deny"
           :reject (lambda (message)
                     (push (cons 'prompt message) rejects))))
        (should (= (hash-table-count
                    (hermes-dashboard-transport-client-pending client))
                   2))
        (funcall on-close 'fake-websocket)
        (should-not (hermes-dashboard-transport-client-websocket client))
        (should-not (hermes-dashboard-transport-client-ready-p client))
        (should (= (hash-table-count
                    (hermes-dashboard-transport-client-pending client))
                   0))
        (dolist (kind '(control prompt))
          (should (string-match-p "WebSocket closed"
                                  (alist-get kind rejects))))
        (should (equal (plist-get (car events) :status) "closed"))))))

(ert-deftest hermes-transport-dashboard-request-timeout-rejects-pending ()
  "An unanswered request is rejected once its timeout timer fires."
  (let ((client (make-hermes-dashboard-transport-client
                 :token "secret-token"
                 :websocket 'fake-websocket
                 :ready-p t
                 :pending (make-hash-table :test #'equal)))
        (hermes-dashboard-transport-websocket-send-function #'ignore)
        (hermes-dashboard-transport-request-timeout 30)
        timer-callback rejected)
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (_secs _repeat fn &rest args)
                 (setq timer-callback (cons fn args))
                 'fake-timer))
              ((symbol-function 'cancel-timer) #'ignore))
      (hermes-dashboard-transport-request
       client "session.create" nil nil
       (lambda (message) (setq rejected message)))
      (should (= (hash-table-count
                  (hermes-dashboard-transport-client-pending client))
                 1))
      (apply (car timer-callback) (cdr timer-callback))
      (should (= (hash-table-count
                  (hermes-dashboard-transport-client-pending client))
                 0))
      (should (string-match-p "timed out" rejected))
      (should (string-match-p "session.create" rejected)))))

(ert-deftest hermes-transport-dashboard-request-timeout-varies-by-method ()
  "A prompt submission gets longer than the customizable RPC timeout."
  (let ((client (make-hermes-dashboard-transport-client
                 :websocket 'fake-websocket
                 :ready-p t
                 :pending (make-hash-table :test #'equal)))
        (hermes-dashboard-transport-websocket-send-function #'ignore)
        (hermes-dashboard-transport-request-timeout 30)
        timeouts)
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (seconds _repeat _function &rest _args)
                 (push seconds timeouts)
                 'fake-timer)))
      (hermes-dashboard-transport-request client "session.create")
      (hermes-dashboard-transport-request client "prompt.submit")
      (hermes-dashboard-transport-request client "session.compress")
      (should (equal (nreverse timeouts) '(30 1800 1800))))))

(ert-deftest hermes-transport-dashboard-model-save-key-sends-key-never-logs-it ()
  "`model.save_key' sends slug/api_key/session_id; a rejection never echoes the key."
  (let ((client (make-hermes-dashboard-transport-client
                 :websocket 'fake-websocket
                 :ready-p t
                 :pending (make-hash-table :test #'equal)))
        (hermes-dashboard-transport-request-timeout 30)
        sent timer-callback rejected)
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (_secs _repeat fn &rest args)
                 (setq timer-callback (cons fn args))
                 'fake-timer))
              ((symbol-function 'cancel-timer) #'ignore))
      (let ((hermes-dashboard-transport-websocket-send-function
             (lambda (_ws text) (setq sent text))))
        (hermes-dashboard-transport-model-save-key
         client "deepseek" "sk-super-secret" :session-id "s1"
         :reject (lambda (message) (setq rejected message))))
      (let ((params (alist-get 'params (json-parse-string sent :object-type 'alist))))
        (should (equal (alist-get 'slug params) "deepseek"))
        (should (equal (alist-get 'api_key params) "sk-super-secret"))
        (should (equal (alist-get 'session_id params) "s1")))
      ;; The transport does not auto-redact api_key, so the error path must not
      ;; interpolate request params: a rejection names the method, never the key.
      (apply (car timer-callback) (cdr timer-callback))
      (should (string-match-p "model.save_key" rejected))
      (should-not (string-match-p "sk-super-secret" rejected)))))

(ert-deftest hermes-transport-dashboard-error-rejects-pending-requests ()
  (let (on-error rejected events)
    (cl-letf (((symbol-function 'hermes-dashboard-transport--require-websocket)
               #'ignore)
              ((symbol-function 'websocket-open)
               (lambda (_url &rest args)
                 (setq on-error (plist-get args :on-error))
                 'fake-websocket)))
      (let ((client (make-hermes-dashboard-transport-client
                     :host "127.0.0.1"
                     :port 4567
                     :token "secret-token"
                     :websocket 'fake-websocket
                     :ready-p t
                     :pending (make-hash-table :test #'equal)
                     :callback (lambda (event) (push event events)))))
        (hermes-dashboard-transport--default-websocket-open
         "ws://127.0.0.1:4567/api/ws?token=secret-token" client)
        (let ((hermes-dashboard-transport-websocket-send-function #'ignore))
          (hermes-dashboard-transport-session-interrupt
           client
           :reject (lambda (message) (setq rejected message))))
        (should (= (hash-table-count
                    (hermes-dashboard-transport-client-pending client))
                   1))
        (funcall on-error 'fake-websocket 'error "socket died")
        (should-not (hermes-dashboard-transport-client-websocket client))
        (should-not (hermes-dashboard-transport-client-ready-p client))
        (should (= (hash-table-count
                    (hermes-dashboard-transport-client-pending client))
                   0))
        (should (string-match-p "socket died" rejected))
        (should (= (cl-count "closed" events
                             :key (lambda (event) (plist-get event :status))
                             :test #'equal)
                   1))))))

(ert-deftest hermes-transport-dashboard-error-with-unhandled-pending-emits-once ()
  (let (on-error events)
    (cl-letf (((symbol-function 'hermes-dashboard-transport--require-websocket)
               #'ignore)
              ((symbol-function 'websocket-open)
               (lambda (_url &rest args)
                 (setq on-error (plist-get args :on-error))
                 'fake-websocket)))
      (let ((client (make-hermes-dashboard-transport-client
                     :host "127.0.0.1"
                     :port 4567
                     :token "secret-token"
                     :websocket 'fake-websocket
                     :ready-p t
                     :pending (make-hash-table :test #'equal)
                     :callback (lambda (event) (push event events)))))
        (hermes-dashboard-transport--default-websocket-open
         "ws://127.0.0.1:4567/api/ws?token=secret-token" client)
        (let ((hermes-dashboard-transport-websocket-send-function #'ignore))
          (hermes-dashboard-transport-prompt-submit client "hello"))
        (funcall on-error 'fake-websocket 'error "socket died")
        (should (= (hash-table-count
                    (hermes-dashboard-transport-client-pending client))
                   0))
        (should (= (cl-count 'error events
                             :key (lambda (event) (plist-get event :type)))
                   1))
        (let ((event (cl-find 'error events
                              :key (lambda (e) (plist-get e :type)))))
          (should (equal (plist-get event :method) "prompt.submit"))
          (should (string-match-p "socket died"
                                  (plist-get event :content))))))))

(ert-deftest hermes-transport-dashboard-resume-does-not-store-session-id ()
  "A `session.resume' response must not mutate the shared client.
Session identity is buffer-local; the shared transport client stays
transport-only so two chat buffers sharing one socket cannot clobber each
other's session."
  :tags '(shared-socket-isolation)
  (let ((client (make-hermes-dashboard-transport-client
                 :websocket 'fake-websocket
                 :pending (make-hash-table :test #'equal)
                 :callback #'ignore))
        (hermes-dashboard-transport-websocket-send-function #'ignore))
    (hermes-dashboard-transport-request client "session.resume" nil)
    (hermes-dashboard-transport--handle-frame
     client (hermes-dashboard-transport--encode-frame
             '((jsonrpc . "2.0")
               (id . "hermes-el-1")
               (result . ((session_id . "sid-live")
                          (resumed . "sid-stored"))))))
    (should-not (hermes-dashboard-transport-client-session-id client))
    (should-not (hermes-dashboard-transport-client-stored-session-id client))))

(ert-deftest hermes-transport-dashboard-connect-error-redacts-token ()
  (let (events)
    (cl-letf (((symbol-function 'hermes-dashboard-transport--generate-token)
               (lambda () "secret-token"))
              ((symbol-function 'hermes-dashboard-transport--pick-port)
               (lambda () 4567)))
      (let ((hermes-dashboard-transport-make-process-function
             (lambda (&rest _plist) 'fake-process))
            (hermes-dashboard-transport-start-mode 'spawn)
            (hermes-dashboard-transport-connect-retries 1)
            (hermes-dashboard-transport-ready-timeout nil)
            (hermes-dashboard-transport-websocket-open-function
             (lambda (url _client)
               (error "connect failed: %s" url))))
        (hermes-dashboard-transport-start
         :callback (lambda (event) (push event events)))
        (let ((text (format "%S" events)))
          (should (string-match-p "<redacted>" text))
          (should-not (string-match-p "secret-token" text)))))))

(ert-deftest hermes-transport-dashboard-user-error-redacts-token ()
  (let ((open-attempts 0)
        (token "leaky-dashboard-token-abc123")
        events)
    (cl-letf (((symbol-function 'hermes-dashboard-transport--generate-token)
               (lambda () token))
              ((symbol-function 'hermes-dashboard-transport--pick-port)
               (lambda () 4567)))
      (let ((hermes-dashboard-transport-make-process-function
             (lambda (&rest _plist) 'fake-process))
            (hermes-dashboard-transport-start-mode 'spawn)
            (hermes-dashboard-transport-connect-retries 3)
            (hermes-dashboard-transport-ready-timeout nil)
            (hermes-dashboard-transport-websocket-open-function
             (lambda (url _client)
               (cl-incf open-attempts)
               (user-error "bad websocket url %s" url))))
        (hermes-dashboard-transport-start
         :callback (lambda (event) (push event events)))
        (should (= open-attempts 1))
        (let ((text (format "%S" events)))
          (should (string-match-p "<redacted>" text))
          (should-not (string-match-p token text)))))))

(ert-deftest hermes-transport-dashboard-spawn-token-uses-cryptographic-bytes ()
  "Every token requests fresh entropy and retains the hex wire representation."
  (let ((bytes (apply #'unibyte-string (number-sequence 224 255)))
        calls)
    (cl-letf (((symbol-function 'hermes-dashboard-transport--random-bytes)
               (lambda (count) (push count calls) bytes))
              ((symbol-function 'random)
               (lambda (&rest _) (ert-fail "Token used noncryptographic random"))))
      (dotimes (_ 2)
        (let ((token (hermes-dashboard-transport--generate-token)))
          (should (string-match-p "\\`[0-9a-f]\\{64\\}\\'" token))
          (should (equal token (secure-hash 'sha256 bytes))))))
    (should (equal calls '(32 32)))))

(ert-deftest hermes-transport-dashboard-spawn-token-entropy-failure-stops-start ()
  "Missing cryptographic entropy fails before spawning or connecting."
  (let* (spawned connected
         (hermes-dashboard-transport-make-process-function
          (lambda (&rest _) (setq spawned t) (error "Unexpected spawn")))
         (hermes-dashboard-transport-websocket-open-function
          (lambda (&rest _) (setq connected t) (error "Unexpected connection"))))
    (cl-letf (((symbol-function 'hermes-dashboard-transport--random-bytes)
               (lambda (_) (error "Entropy unavailable"))))
      (should (equal (should-error
                      (hermes-dashboard-transport-start :start-mode 'spawn :port 4567))
                     '(error "Entropy unavailable"))))
    (should-not spawned)
    (should-not connected)))

(ert-deftest hermes-transport-dashboard-start-process-error-redacts-token ()
  (let ((token "leaky-dashboard-token-abc123")
        events)
    (cl-letf (((symbol-function 'hermes-dashboard-transport--generate-token)
               (lambda () token))
              ((symbol-function 'hermes-dashboard-transport--pick-port)
               (lambda () 4567)))
      (let ((hermes-dashboard-transport-start-mode 'spawn)
            (hermes-dashboard-transport-make-process-function
             (lambda (&rest plist)
               (error "spawn failed with env %S" (plist-get plist :env)))))
        (let ((message (condition-case error
                           (progn
                             (hermes-dashboard-transport-start
                              :callback (lambda (event) (push event events)))
                             nil)
                         (user-error (error-message-string error))
                         (error (error-message-string error)))))
          (should message)
          (should (string-match-p "<redacted>" message))
          (should-not (string-match-p token message))
          (should-not (string-match-p token (format "%S" events))))))))

(ert-deftest hermes-transport-dashboard-start-cleans-process-on-connect-failure ()
  (let (deleted)
    (cl-letf (((symbol-function 'hermes-dashboard-transport--generate-token)
               (lambda () "secret-token"))
              ((symbol-function 'hermes-dashboard-transport--pick-port)
               (lambda () 4567))
              ((symbol-function 'delete-process)
               (lambda (process) (setq deleted process))))
      (let ((hermes-dashboard-transport-start-mode 'spawn)
            (hermes-dashboard-transport-make-process-function
             (lambda (&rest _plist) 'fake-process))
            (hermes-dashboard-transport-connect-retries 1)
            (hermes-dashboard-transport-ready-timeout nil)
            (hermes-dashboard-transport-websocket-open-function
             (lambda (_url _client) (error "dashboard not ready"))))
        (hermes-dashboard-transport-start)
        (should (eq deleted 'fake-process))))))

(ert-deftest hermes-transport-dashboard-does-not-retry-user-errors ()
  (let ((open-attempts 0)
        scheduled)
    (cl-letf (((symbol-function 'hermes-dashboard-transport--generate-token)
               (lambda () "secret-token"))
              ((symbol-function 'hermes-dashboard-transport--pick-port)
               (lambda () 4567)))
      (let ((hermes-dashboard-transport-start-mode 'spawn)
            (hermes-dashboard-transport-make-process-function
             (lambda (&rest _plist) 'fake-process))
            (hermes-dashboard-transport-connect-retries 3)
            (hermes-dashboard-transport-ready-timeout nil)
            (hermes-dashboard-transport-schedule-function
             (lambda (delay fn &rest args) (push delay scheduled) (apply fn args)))
            (hermes-dashboard-transport-websocket-open-function
             (lambda (_url _client)
               (cl-incf open-attempts)
               (user-error "Install websocket.el"))))
        (hermes-dashboard-transport-start)
        (should (= open-attempts 1))
        (should-not scheduled)))))

(ert-deftest hermes-transport-dashboard-default-start-mode-is-remote ()
  "The default start mode attaches to an externally managed dashboard."
  (should (eq (default-value 'hermes-dashboard-transport-start-mode) 'remote))
  (should (eq (plist-get (hermes-dashboard-transport--resolve-target
                          :host "127.0.0.1" :port 9119)
                         :mode)
              'remote))
  (should (eq (plist-get (hermes-dashboard-transport--resolve-target
                          :host "127.0.0.1" :port 9119 :start-mode 'auto)
                         :mode)
              'spawn)))

(ert-deftest hermes-transport-dashboard-readiness-window-is-bounded ()
  "The async connect retry window covers a cold start without the old 45s budget."
  (let ((window (* (1- hermes-dashboard-transport-connect-retries)
                   hermes-dashboard-transport-connect-retry-delay)))
    (should (>= window 5))
    (should (<= window 20))))

(ert-deftest hermes-transport-dashboard-live-spawn-extends-connect-window ()
  "A live spawned child keeps startup connecting past the attach budget."
  (skip-unless (executable-find "sleep"))
  (dolist (live '(t nil))
    (let ((open-attempts 0) child)
      (cl-letf (((symbol-function 'hermes-dashboard-transport--generate-token)
                 (lambda () "secret-token"))
                ((symbol-function 'hermes-dashboard-transport--pick-port)
                 (lambda () 4567)))
        (let ((hermes-dashboard-transport-make-process-function
               (lambda (&rest _plist)
                 (if (not live)
                     'fake-process
                   (setq child (make-process :name "hermes-test-spawn"
                                             :command '("sleep" "60")
                                             :noquery t)))))
              (hermes-dashboard-transport-connect-retries 2)
              (hermes-dashboard-transport-connect-retry-delay 0.25)
              (hermes-dashboard-transport-spawn-connect-timeout 1)
              (hermes-dashboard-transport-ready-timeout nil)
              (hermes-dashboard-transport-schedule-function
               (lambda (_delay fn &rest args) (apply fn args)))
              (hermes-dashboard-transport-websocket-open-function
               (lambda (_url _client)
                 (cl-incf open-attempts)
                 (error "dashboard not listening yet"))))
          (unwind-protect
              (progn
                (hermes-dashboard-transport-start :start-mode 'spawn :port 4567)
                (should (= open-attempts (if live 4 2))))
            (when (process-live-p child) (delete-process child))))))))

(ert-deftest hermes-transport-dashboard-ready-timeout-starts-at-socket-open ()
  "The `gateway.ready' window opens with the socket, not at spawn time."
  (let ((open-attempts 0) scheduled)
    (cl-letf (((symbol-function 'hermes-dashboard-transport--generate-token)
               (lambda () "secret-token"))
              ((symbol-function 'hermes-dashboard-transport--pick-port)
               (lambda () 4567)))
      (let ((hermes-dashboard-transport-make-process-function
             (lambda (&rest _plist) 'fake-process))
            (hermes-dashboard-transport-connect-retries 3)
            (hermes-dashboard-transport-connect-retry-delay 0.25)
            (hermes-dashboard-transport-ready-timeout 15)
            (hermes-dashboard-transport-schedule-function
             (lambda (delay fn &rest args) (push (list delay fn args) scheduled) 'timer))
            (hermes-dashboard-transport-websocket-open-function
             (lambda (_url _client)
               (cl-incf open-attempts)
               (if (= open-attempts 1) (error "not listening yet") 'fake-websocket))))
        (hermes-dashboard-transport-start :start-mode 'spawn :port 4567)
        ;; Only the connect retry waits while the dashboard is not listening.
        (should (equal (mapcar #'car scheduled) '(0.25)))
        (let ((retry (car scheduled)))
          (setq scheduled nil)
          (apply (nth 1 retry) (nth 2 retry)))
        (should (= open-attempts 2))
        (should (equal (mapcar #'car scheduled) '(15)))))))

(ert-deftest hermes-transport-dashboard-start-resolves-on-gateway-ready ()
  "Start returns a not-yet-ready client; `gateway.ready' marks it ready."
  (let (events)
    (cl-letf (((symbol-function 'hermes-dashboard-transport--generate-token)
               (lambda () "secret-token"))
              ((symbol-function 'hermes-dashboard-transport--pick-port)
               (lambda () 4567)))
      (let ((hermes-dashboard-transport-command "hermes")
            (hermes-dashboard-transport-make-process-function
             (lambda (&rest _plist) 'fake-process))
            (hermes-dashboard-transport-ready-timeout nil)
            (hermes-dashboard-transport-websocket-open-function
             (lambda (_url _client) 'fake-websocket)))
        (let ((client (hermes-dashboard-transport-start
                       :callback (lambda (event) (push event events)))))
          (should-not (hermes-dashboard-transport-client-ready-p client))
          (hermes-dashboard-transport--handle-frame
           client (hermes-dashboard-transport--encode-frame
                   '((jsonrpc . "2.0")
                     (method . "event")
                     (params . ((type . "gateway.ready"))))))
          (should (hermes-dashboard-transport-client-ready-p client))
          (should (cl-find "gateway.ready" events
                           :key (lambda (event) (plist-get event :event))
                           :test #'equal)))))))

(ert-deftest hermes-transport-dashboard-ready-settles-startup-event ()
  "Readiness re-reports the startup event as settled before `gateway.ready'."
  (let (events)
    (cl-letf (((symbol-function 'hermes-dashboard-transport--generate-token)
               (lambda () "secret-token"))
              ((symbol-function 'hermes-dashboard-transport--pick-port)
               (lambda () 4567)))
      (let ((hermes-dashboard-transport-command "hermes")
            (hermes-dashboard-transport-start-mode 'spawn)
            (hermes-dashboard-transport-make-process-function
             (lambda (&rest _plist) 'fake-process))
            (hermes-dashboard-transport-ready-timeout nil)
            (hermes-dashboard-transport-websocket-open-function
             (lambda (_url _client) 'fake-websocket)))
        (let* ((client (hermes-dashboard-transport-start
                        :callback (lambda (event) (push event events))))
               (summary (lambda ()
                          (mapcar (lambda (event)
                                    (list (plist-get event :event)
                                          (plist-get event :status)
                                          (plist-get event :content)))
                                  (seq-filter
                                   (lambda (event)
                                     (member (plist-get event :event)
                                             '("dashboard.starting"
                                               "gateway.ready")))
                                   (reverse events)))))
               (content (plist-get (car events) :content)))
          (should (string-prefix-p "Starting Hermes dashboard on " content))
          (should (equal (funcall summary)
                         `(("dashboard.starting" "starting" ,content))))
          (hermes-dashboard-transport--handle-frame
           client (hermes-dashboard-transport--encode-frame
                   '((jsonrpc . "2.0")
                     (method . "event")
                     (params . ((type . "gateway.ready"))))))
          (should (equal (funcall summary)
                         `(("dashboard.starting" "starting" ,content)
                           ("dashboard.starting" "ready" ,content)
                           ("gateway.ready" "ready"
                            "Hermes dashboard connected")))))))))

(ert-deftest hermes-transport-dashboard-connection-error-omits-process-arguments ()
  "A refused connection names the reason, not every connection argument."
  (let ((client (make-hermes-dashboard-transport-client
                 :host "127.0.0.1" :port 4567 :token "secret-token")))
    ;; The condition `make-network-process' signals when nothing listens.
    (should (equal (hermes-dashboard-transport--connection-error-message
                    client
                    '(file-error "make client process failed" "Connection refused"
                                 :name "websocket to ws://127.0.0.1:4567/api/ws?token=secret-token"
                                 :buffer nil :host "127.0.0.1" :service 4567
                                 :nowait nil))
                   (concat "Hermes dashboard WebSocket did not become ready at "
                           "ws://127.0.0.1:4567/api/ws?token=<redacted> "
                           "(make client process failed: Connection refused)")))
    ;; Other conditions keep their data, with secrets still redacted.
    (should (equal (hermes-dashboard-transport--condition-message
                    client '(file-error "Opening input file" "No such file or directory"
                                        "/tmp/secret-token"))
                   "Opening input file: No such file or directory, /tmp/<redacted>"))
    (should (equal (hermes-dashboard-transport--condition-message
                    client '(wrong-type-argument stringp :token))
                   "Wrong type argument: stringp, :token"))))

(ert-deftest hermes-transport-dashboard-dotted-condition-message ()
  "Dotted conditions still produce a message instead of signalling."
  (let ((client (make-hermes-dashboard-transport-client
                 :host "127.0.0.1" :port 4567 :token "secret-token")))
    (dolist (condition '((file-error . "x") (file-error "a" . "b")))
      (should (stringp (hermes-dashboard-transport--condition-message
                        client condition))))))

(ert-deftest hermes-transport-dashboard-connect-limit-uses-live-predicate ()
  "The spawn connect window follows the injectable process-live predicate."
  (skip-unless (executable-find "sleep"))
  (let ((child (make-process :name "hermes-test-limit" :command '("sleep" "60")
                             :noquery t)))
    (unwind-protect
        (let ((client (make-hermes-dashboard-transport-client
                       :host "127.0.0.1" :port 4567 :token "secret-token"
                       :credential-kind 'spawn :process child))
              (hermes-dashboard-transport-connect-retries 2)
              (hermes-dashboard-transport-connect-retry-delay 0.25)
              (hermes-dashboard-transport-spawn-connect-timeout 1))
          (should (= 4 (hermes-dashboard-transport--connect-attempt-limit client)))
          (let ((hermes-dashboard-transport-process-live-p-function #'ignore))
            (should (= 2 (hermes-dashboard-transport--connect-attempt-limit
                          client)))))
      (delete-process child))))

(ert-deftest hermes-transport-dashboard-start-timeout-cleans-websocket ()
  (let (closed deleted opened-client)
    (cl-letf (((symbol-function 'hermes-dashboard-transport--generate-token)
               (lambda () "secret-token"))
              ((symbol-function 'hermes-dashboard-transport--pick-port)
               (lambda () 4567))
              ((symbol-function 'websocket-close)
               (lambda (websocket) (setq closed websocket)))
              ((symbol-function 'delete-process)
               (lambda (process) (setq deleted process))))
      (let ((hermes-dashboard-transport-start-mode 'spawn)
            (hermes-dashboard-transport-make-process-function
             (lambda (&rest _plist) 'fake-process))
            (hermes-dashboard-transport-ready-timeout 1)
            (hermes-dashboard-transport-schedule-function
             (lambda (_delay fn &rest args) (apply fn args)))
            (hermes-dashboard-transport-websocket-open-function
             (lambda (_url client)
               (setq opened-client client)
               'fake-websocket)))
        (hermes-dashboard-transport-start)
        (should (eq closed 'fake-websocket))
        (should (eq deleted 'fake-process))
        (should opened-client)
        (should-not (hermes-dashboard-transport-client-websocket opened-client))
        (should-not (hermes-dashboard-transport-client-ready-p opened-client))
        (should-not (hermes-dashboard-transport-client-process opened-client))))))

(ert-deftest hermes-transport-dashboard-stop-releases-resources-and-rejects-pending ()
  (let (closed deleted rejected events)
    (cl-letf (((symbol-function 'websocket-close)
               (lambda (websocket) (setq closed websocket)))
              ((symbol-function 'delete-process)
               (lambda (process) (setq deleted process))))
      (let* ((pending (make-hash-table :test #'equal))
             (client (make-hermes-dashboard-transport-client
                      :process 'fake-process
                      :websocket 'fake-websocket
                      :ready-p t
                      :token "secret-token"
                      :pending pending
                      :callback (lambda (event) (push event events)))))
        (puthash "req-1"
                 (list :method "session.create"
                       :reject (lambda (message) (setq rejected message)))
                 pending)
        (hermes-dashboard-transport-stop client "stopped secret-token")
        (should (eq closed 'fake-websocket))
        (should (eq deleted 'fake-process))
        (should-not (hermes-dashboard-transport-client-websocket client))
        (should-not (hermes-dashboard-transport-client-process client))
        (should-not (hermes-dashboard-transport-client-ready-p client))
        (should (= (hash-table-count
                    (hermes-dashboard-transport-client-pending client))
                   0))
        (should (string-match-p "stopped" rejected))
        (should (string-match-p "<redacted>" rejected))
        (should-not (string-match-p "secret-token" rejected))
        (should-not events)))))

(ert-deftest hermes-transport-dashboard-public-readiness-settlement ()
  "The public readiness API preserves immediate and single-shot delivery."
  (dolist (state '(no-promise ready pending-resolve pending-reject resolved rejected))
    (let* ((promise (unless (eq state 'no-promise) (hermes--promise-make)))
           (client (make-hermes-dashboard-transport-client
                    :ready-p (eq state 'ready) :ready-promise promise))
           calls)
      (pcase state
        ('resolved (hermes--promise-resolve promise t))
        ('rejected (hermes--promise-reject promise "Not ready")))
      (hermes-dashboard-transport-when-ready
       client (lambda () (push 'ready calls))
       (lambda (reason) (push reason calls)))
      (when (memq state '(pending-resolve pending-reject))
        (should-not calls)
        (if (eq state 'pending-resolve)
            (hermes--promise-resolve promise t)
          (hermes--promise-reject promise "Not ready")))
      (should (equal calls (if (memq state '(pending-reject rejected))
                              '("Not ready") '(ready))))
      (when promise
        (hermes--promise-resolve promise t)
        (hermes--promise-reject promise "Late failure"))
      (should (= (length calls) 1)))))

(ert-deftest hermes-transport-dashboard-request-sends-immediately-when-ready ()
  "A client without a readiness promise sends the frame at once."
  (let* ((client (make-hermes-dashboard-transport-client :token "t"))
         (sent nil)
         (hermes-dashboard-transport-request-timeout nil)
         (hermes-dashboard-transport-websocket-send-function
          (lambda (_ws text) (push text sent))))
    (hermes-dashboard-transport-request client "ping")
    (should (= (length sent) 1))))

(ert-deftest hermes-transport-dashboard-request-defers-until-ready ()
  "A request waits for the client's readiness promise before sending."
  (let* ((client (make-hermes-dashboard-transport-client :token "t"))
         (ready (hermes--promise-make))
         (sent nil)
         (rejected nil)
         (hermes-dashboard-transport-request-timeout nil)
         (hermes-dashboard-transport-websocket-send-function
          (lambda (_ws text) (push text sent))))
    (setf (hermes-dashboard-transport-client-ready-promise client) ready)
    (hermes-dashboard-transport-request client "ping" nil #'ignore
                                        (lambda (_m) (setq rejected t)))
    (should (null sent))
    (hermes--promise-resolve ready client)
    (should (= (length sent) 1))
    (should-not rejected)))

(ert-deftest hermes-transport-dashboard-request-rejected-when-readiness-fails ()
  "A rejected readiness promise rejects the deferred request without sending."
  (let* ((client (make-hermes-dashboard-transport-client :token "session-secret"))
         (ready (hermes--promise-make))
         (sent nil)
         (reason nil)
         (hermes-dashboard-transport-request-timeout nil)
         (hermes-dashboard-transport-websocket-send-function
          (lambda (_ws text) (push text sent))))
    (setf (hermes-dashboard-transport-client-ready-promise client) ready)
    (hermes-dashboard-transport-request client "ping" nil #'ignore
                                        (lambda (m) (setq reason m)))
    (hermes--promise-reject ready "connect failed")
    (should (null sent))
    (should (string-match-p "connect failed" reason))))

(ert-deftest hermes-transport-dashboard-jsonrpc-correlates-responses ()
  (let* ((sent nil)
         (first-result nil)
         (second-result nil)
         (client (make-hermes-dashboard-transport-client
                  :websocket 'fake-websocket
                  :pending (make-hash-table :test #'equal)
                  :callback #'ignore))
         (hermes-dashboard-transport-websocket-send-function
          (lambda (_websocket text)
            (push (hermes-dashboard-transport--decode-frame text) sent))))
    (hermes-dashboard-transport-request
     client "session.create" '((cols . 80))
     (lambda (result) (setq first-result result)))
    (hermes-dashboard-transport-request
     client "prompt.submit" '((session_id . "sid") (text . "hello"))
     (lambda (result) (setq second-result result)))
    (let ((ids (mapcar (lambda (frame) (alist-get 'id frame)) sent)))
      (should (equal ids '("hermes-el-2" "hermes-el-1")))
      (should (= (hash-table-count
                  (hermes-dashboard-transport-client-pending client))
                 2)))
    (hermes-dashboard-transport--handle-frame
     client "{\"jsonrpc\":\"2.0\",\"id\":\"hermes-el-2\",\"result\":{\"ok\":true}}")
    (hermes-dashboard-transport--handle-frame
     client "{\"jsonrpc\":\"2.0\",\"id\":\"hermes-el-1\",\"result\":{\"session_id\":\"sid\"}}")
    (should (equal second-result '((ok . t))))
    (should (equal first-result '((session_id . "sid"))))
    (should (= (hash-table-count
                (hermes-dashboard-transport-client-pending client))
               0))))

(ert-deftest hermes-transport-dashboard-jsonrpc-error-rejects-pending-request ()
  (let* ((sent nil)
         rejected
         (client (make-hermes-dashboard-transport-client
                  :websocket 'fake-websocket
                  :pending (make-hash-table :test #'equal)
                  :callback #'ignore))
         (hermes-dashboard-transport-websocket-send-function
          (lambda (_websocket text)
            (push (hermes-dashboard-transport--decode-frame text) sent))))
    (hermes-dashboard-transport-command-dispatch
     client "nope" "arg"
     :reject (lambda (message) (setq rejected message)))
    (should (= (hash-table-count
                (hermes-dashboard-transport-client-pending client))
               1))
    (hermes-dashboard-transport--handle-frame
     client (hermes-dashboard-transport--encode-frame
             '((jsonrpc . "2.0")
               (id . "hermes-el-1")
               (error . ((code . -32601)
                         (message . "unknown command"))))))
    (should (equal rejected "unknown command"))
    (should (= (hash-table-count
                (hermes-dashboard-transport-client-pending client))
               0))))

(defun hermes-test--jsonrpc-response (client id errorp)
  "Feed CLIENT a serialized response for ID, with an error when ERRORP."
  (hermes-dashboard-transport--handle-frame
   client (hermes-dashboard-transport--encode-frame
           `((jsonrpc . "2.0") (id . ,id)
             ,(if errorp '(error . ((code . -32601) (message . "old failure")))
                '(result . ((ok . t))))))))

(defun hermes-test--jsonrpc-retired-response (retirement)
  "Check late success and error isolation after RETIREMENT."
  (dolist (errorp '(nil t))
    (ert-info ((format "%s, late error: %s" retirement errorp))
      (let* (events cancelled timers (old-calls 0) (new-calls 0)
             (hermes-dashboard-transport-request-timeout 60)
             (hermes-dashboard-transport-websocket-send-function #'ignore)
             (client (make-hermes-dashboard-transport-client
                      :callback (lambda (event) (push event events))))
             (owner (list 'old))
             (hermes-dashboard-transport-request-owner owner))
        (cl-letf (((symbol-function 'run-at-time)
                   (lambda (&rest _) (let ((timer (list 'timer)))
                                       (push timer timers) timer)))
                  ((symbol-function 'cancel-timer)
                   (lambda (timer) (push timer cancelled))))
          (let ((old (if (eq retirement 'unknown) "unknown-id"
                       (hermes-dashboard-transport-request
                        client "prompt.submit" nil
                        (lambda (_) (cl-incf old-calls))
                        (lambda (_) (cl-incf old-calls))))))
            (pcase retirement
              ('success (hermes-test--jsonrpc-response client old nil))
              ('reject (hermes-test--jsonrpc-response client old t))
              ('timeout (hermes-dashboard-transport--on-request-timeout client old))
              ('cancel (hermes-dashboard-transport-cancel-owner-requests client owner)))
            (should (= old-calls (if (memq retirement '(cancel unknown)) 0 1)))
            (should (equal cancelled timers))
            (let* ((prior old-calls)
                   (new (hermes-dashboard-transport-request
                         client "prompt.submit" nil
                         (lambda (_) (cl-incf new-calls))
                         (lambda (_) (cl-incf new-calls))))
                   (pending (hermes-dashboard-transport-client-pending client))
                   (record (gethash new pending))
                   (timer (plist-get record :timer))
                   (prior-timers timers) (prior-cancelled cancelled))
              (hermes-dashboard-transport-subscribe-session
               client (hermes-dashboard-transport-subscribe
                       client (lambda (event) (push event events))) "successor-session")
              (hermes-test--jsonrpc-response client old errorp)
              (should (= old-calls prior))
              (should (= new-calls 0))
              (should (eq record (gethash new pending)))
              (should (eq timer (plist-get record :timer)))
              (should (eq timers prior-timers))
              (should (eq cancelled prior-cancelled))
              (should (= (hash-table-count pending) 1))
              (should-not events))))))))

(ert-deftest hermes-transport-dashboard-jsonrpc-retired-success ()
  (hermes-test--jsonrpc-retired-response 'success))
(ert-deftest hermes-transport-dashboard-jsonrpc-retired-reject ()
  (hermes-test--jsonrpc-retired-response 'reject))
(ert-deftest hermes-transport-dashboard-jsonrpc-retired-timeout ()
  (hermes-test--jsonrpc-retired-response 'timeout))
(ert-deftest hermes-transport-dashboard-jsonrpc-retired-cancel ()
  (hermes-test--jsonrpc-retired-response 'cancel))
(ert-deftest hermes-transport-dashboard-jsonrpc-retired-unknown ()
  (hermes-test--jsonrpc-retired-response 'unknown))

(ert-deftest hermes-transport-dashboard-callback-failure-is-request-local ()
  "Callback errors and quits settle once without broadcasting frame errors."
  (dolist (outcome '(resolve reject timeout teardown))
    (dolist (condition '(error quit))
      (let* (events diagnostics (calls 0) (sibling-calls 0)
             (hermes-dashboard-transport-request-timeout nil)
             (hermes-dashboard-transport-websocket-send-function #'ignore)
             (client (make-hermes-dashboard-transport-client
                      :callback (lambda (event) (push event events))))
             (callback (lambda (_value)
                         (cl-incf calls)
                         (signal condition '("private response payload"))))
             (id (hermes-dashboard-transport-request
                  client "session.config.get" nil callback callback))
             (sibling (hermes-dashboard-transport-request
                       client "ping" nil (lambda (_) (cl-incf sibling-calls))
                       (lambda (_) (cl-incf sibling-calls)))))
        (cl-letf (((symbol-function 'message)
                   (lambda (format-string &rest args)
                     (push (apply #'format format-string args) diagnostics))))
          (let (escaped-quit)
            (condition-case nil
                (pcase outcome
                  ('resolve (hermes-test--jsonrpc-response client id nil))
                  ('reject (hermes-test--jsonrpc-response client id t))
                  ('timeout (hermes-dashboard-transport--on-request-timeout client id))
                  ('teardown (hermes-dashboard-transport-stop client nil nil t)))
              (quit (setq escaped-quit t)))
            (should-not escaped-quit))
          (should (= calls 1))
          (should-not events)
          (unless (eq outcome 'teardown)
            (should (= sibling-calls 0))
            (should (gethash sibling (hermes-dashboard-transport-client-pending client)))
            (hermes-test--jsonrpc-response client sibling nil)
            (should (= sibling-calls 1))
            (should (string-match-p "session.config.get" (format "%s" diagnostics))))
          (hermes-test--jsonrpc-response client id nil)
          (should (= calls 1))
          (should-not (string-match-p "private response payload" (format "%s" diagnostics)))
          (unless (eq outcome 'teardown)
            (hermes-dashboard-transport--handle-frame client "{bad json")
            (should (eq (plist-get (car events) :type) 'error))))))))

(ert-deftest hermes-transport-dashboard-jsonrpc-diagnostic-once-and-unsolicited ()
  (let* (events
         (hermes-dashboard-transport-request-timeout nil)
         (hermes-dashboard-transport-websocket-send-function #'ignore)
         (client (make-hermes-dashboard-transport-client
                  :callback (lambda (event) (push event events))))
         (id (hermes-dashboard-transport-request client "ping")))
    (hermes-test--jsonrpc-response client id t)
    (should (equal (plist-get (car events) :method) "ping"))
    (should (equal (plist-get (car events) :code) -32601))
    (should (equal (plist-get (car events) :content) "old failure"))
    (should (= (length events) 1))
    (hermes-test--jsonrpc-response client id t)
    (should (= (length events) 1))
    (should (= (hash-table-count (hermes-dashboard-transport-client-pending client)) 0))
    (hermes-dashboard-transport--handle-frame
     client "{\"jsonrpc\":\"2.0\",\"method\":\"event\",\"params\":{\"type\":\"error\",\"payload\":{\"message\":\"global failure\"}}}")
    (should (= (length events) 2))
    (should (eq (plist-get (car events) :type) 'error))
    (should (equal (plist-get (car events) :content) "global failure"))))

(ert-deftest hermes-transport-dashboard-jsonrpc-send-failure-clears-pending ()
  (let (rejected events)
    (let* ((client (make-hermes-dashboard-transport-client
                    :websocket 'fake-websocket
                    :pending (make-hash-table :test #'equal)
                    :token "secret-token"
                    :callback (lambda (event) (push event events))))
           (hermes-dashboard-transport-websocket-send-function
            (lambda (_websocket _text)
              (error "send failed for secret-token"))))
      (hermes-dashboard-transport-request
       client "session.create" nil nil
       (lambda (message) (setq rejected message)))
      (should (= (hash-table-count
                  (hermes-dashboard-transport-client-pending client))
                 0))
      (should (string-match-p "send failed" rejected))
      (should (string-match-p "<redacted>" rejected))
      (should-not (string-match-p "secret-token" rejected))
      (should-not events)
      (hermes-dashboard-transport-request client "prompt.submit" nil)
      (should (= (hash-table-count
                  (hermes-dashboard-transport-client-pending client))
                 0))
      (let ((event (car events)))
        (should (eq (plist-get event :type) 'error))
        (should (equal (plist-get event :method) "prompt.submit"))
        (should (string-match-p "send failed" (plist-get event :content)))
        (should (string-match-p "<redacted>" (plist-get event :content)))
        (should-not (string-match-p "secret-token"
                                    (plist-get event :content)))))))

(ert-deftest hermes-transport-dashboard-connects-with-fakes ()
  (let (process-plist opened-url sent events sleeps
                      (open-attempts 0))
    (cl-letf (((symbol-function 'hermes-dashboard-transport--generate-token)
               (lambda () "secret-token"))
              ((symbol-function 'hermes-dashboard-transport--pick-port)
               (lambda () 4567))
              ((symbol-function 'executable-find)
               (lambda (_program) nil))
              ((symbol-function 'file-executable-p)
               (lambda (_file) nil)))
      (let ((hermes-dashboard-transport-command "hermes")
            (hermes-dashboard-transport-url "http://127.0.0.1:4567")
            (hermes-dashboard-transport-start-mode 'spawn)
            (hermes-dashboard-transport-make-process-function
             (lambda (&rest plist)
               (setq process-plist plist)
               'fake-process))
            (hermes-dashboard-transport-connect-retries 2)
            (hermes-dashboard-transport-connect-retry-delay 0.05)
            (hermes-dashboard-transport-ready-timeout nil)
            (hermes-dashboard-transport-schedule-function
             (lambda (delay fn &rest args) (push delay sleeps) (apply fn args)))
            (hermes-dashboard-transport-websocket-open-function
             (lambda (url client)
               (cl-incf open-attempts)
               (setq opened-url url)
               (should (hermes-dashboard-transport-client-p client))
               (if (= open-attempts 1)
                   (error "dashboard not ready")
                 (hermes-dashboard-transport--handle-frame
                  client (hermes-dashboard-transport--encode-frame
                          '((jsonrpc . "2.0")
                            (method . "event")
                            (params . ((type . "gateway.ready")
                                       (session_id . "sid"))))))
                 'fake-websocket)))
            (hermes-dashboard-transport-websocket-send-function
             (lambda (_websocket text)
               (push (hermes-dashboard-transport--decode-frame text) sent))))
        (let ((client (hermes-dashboard-transport-start
                       :callback (lambda (event) (push event events)))))
          (should (eq (hermes-dashboard-transport-client-process client)
                      'fake-process))
          (should (eq (hermes-dashboard-transport-client-websocket client)
                      'fake-websocket))
          (should (= open-attempts 2))
          (should (equal sleeps '(0.05)))
          (should (equal (plist-get process-plist :command)
                         '("hermes" "dashboard" "--no-open" "--tui" "--isolated"
                           "--host" "127.0.0.1" "--port" "4567")))
          (should (member "HERMES_DASHBOARD_SESSION_TOKEN=secret-token"
                          (plist-get process-plist :env)))
          (should (equal opened-url
                         "ws://127.0.0.1:4567/api/ws?token=secret-token"))
          (should-not (string-match-p "secret-token" (format "%S" events)))
          (should (hermes-dashboard-transport-client-ready-p client))
          (hermes-dashboard-transport-session-create client :cols 90 :title "Chat")
          (hermes-dashboard-transport-session-resume client "sid" :cols 90)
          (hermes-dashboard-transport-prompt-submit client "hello")
          (hermes-dashboard-transport-session-interrupt client)
          (hermes-dashboard-transport-session-steer client "cite files")
          (hermes-dashboard-transport-commands-catalog client)
          (hermes-dashboard-transport-command-dispatch client "queue" "next")
          (hermes-dashboard-transport-slash-exec client "queue next")
          (hermes-dashboard-transport-approval-respond client :choice "approve")
          (hermes-dashboard-transport-clarify-respond client "req-1" "answer")
          (hermes-dashboard-transport-sudo-respond client "req-2" "password")
          (hermes-dashboard-transport-secret-respond client "req-3" "value")
          (should (equal (mapcar (lambda (frame) (alist-get 'method frame))
                                 (nreverse sent))
                         '("session.create" "session.resume" "prompt.submit"
                           "session.interrupt" "session.steer"
                           "commands.catalog" "command.dispatch" "slash.exec"
                           "approval.respond" "clarify.respond" "sudo.respond"
                           "secret.respond")))
          (hermes-dashboard-transport--handle-frame
           client (hermes-dashboard-transport--encode-frame
                   '((jsonrpc . "2.0")
                     (method . "event")
                     (params . ((type . "message.delta")
                                (session_id . "sid")
                                (payload . ((text . "hi"))))))))
          (hermes-dashboard-transport--handle-frame
           client (hermes-dashboard-transport--encode-frame
                   '((jsonrpc . "2.0")
                     (method . "event")
                     (params . ((type . "message.complete")
                                (session_id . "sid")
                                (payload . ((text . "done"))))))))
          ;; Startup, the startup event settled by readiness, `gateway.ready'.
          (should (equal (mapcar (lambda (event) (plist-get event :type))
                                 (nreverse events))
                         '(status status status delta done))))))))

(ert-deftest hermes-transport-dashboard-complete-status-is-preserved ()
  (let (events)
    (let ((client (make-hermes-dashboard-transport-client
                   :callback (lambda (event) (push event events)))))
      (hermes-dashboard-transport--handle-frame
       client (hermes-dashboard-transport--encode-frame
               '((jsonrpc . "2.0")
                 (method . "event")
                 (params . ((type . "message.complete")
                            (session_id . "sid")
                            (payload . ((text . "Stopped")
                                        (status . "interrupted")))))))))
    (let ((event (car events)))
      (should (equal (plist-get event :type) 'error))
      (should (equal (plist-get event :event) "message.complete"))
      (should (equal (plist-get event :status) "interrupted"))
      (should (equal (plist-get event :content) "Stopped")))))

(ert-deftest hermes-transport-dashboard-normalization-drop-and-fallback ()
  "Suppressed and invalid snapshots stay empty; unknown events still display."
  (dolist (type '("voice.status" "voice.transcript" "skin.changed" "todo.updated"))
    (should-not
     (hermes-dashboard-transport--normalize-event-frame
      `((params . ((type . ,type) (session_id . "sid")))))))
  (dolist (case '(("tool.future" status "Tool Future")
                  ("future.progress" progress "Future Progress")
                  ("notification.future" status nil)))
    (let* ((type (car case))
           (events (hermes-dashboard-transport--normalize-event-frame
                    `((params . ((type . ,type) (session_id . "sid"))))))
           (event (car events)))
      (should (= (length events) 1))
      (should (equal (plist-get event :event) type))
      (should (equal (plist-get event :session-id) "sid"))
      (should (eq (plist-get event :type) (cadr case)))
      (should (equal (plist-get event :content) (nth 2 case))))))

(ert-deftest hermes-transport-dashboard-normalization-tool-event-order ()
  "Tool completion preserves ordered tool, todo and inline diff projections."
  (let* ((frame (hermes-transport-json-parse-lossless
                 "{\"params\":{\"type\":\"tool.complete\",\"session_id\":\"sid\",\"payload\":{\"name\":\"todo_list\",\"todos\":[],\"revision\":4,\"inline_diff\":\"+line\"}}}"))
         (events (hermes-dashboard-transport--normalize-event-frame frame)))
    (should (equal (mapcar (lambda (event) (plist-get event :type)) events)
                   '(tool todo diff)))
    (should (equal (plist-get (nth 1 events) :snapshot) '(:items nil :revision 4)))
    (should (equal (plist-get (nth 2 events) :content) "+line"))))

(ert-deftest hermes-transport-dashboard-normalizes-message-interim ()
  "An interim assistant boundary preserves text and stream provenance."
  (let* ((frame '((jsonrpc . "2.0") (method . "event")
                  (params . ((type . "message.interim")
                             (session_id . "sid")
                             (payload . ((text . "candidate")
                                         (already_streamed . t)))))))
         (event (car (hermes-dashboard-transport--normalize-event-frame frame))))
    (should (eq (plist-get event :type) 'interim))
    (should (equal (plist-get event :event) "message.interim"))
    (should (equal (plist-get event :content) "candidate"))
    (should (eq (plist-get event :already-streamed) t))))

(ert-deftest hermes-transport-dashboard-complete-status-done-is-terminal ()
  (let (events)
    (let ((client (make-hermes-dashboard-transport-client
                   :callback (lambda (event) (push event events)))))
      (hermes-dashboard-transport--handle-frame
       client (hermes-dashboard-transport--encode-frame
               '((jsonrpc . "2.0")
                 (method . "event")
                 (params . ((type . "message.complete")
                            (session_id . "sid")
                            (payload . ((text . "Done")
                                        (status . "done")))))))))
    (let ((event (car events)))
      (should (eq (plist-get event :type) 'done))
      (should (equal (plist-get event :event) "message.complete"))
      (should (equal (plist-get event :status) "done"))
      (should (equal (plist-get event :content) "Done")))))

(ert-deftest hermes-transport-dashboard-normalizes-session-info ()
  (let (events)
    (let ((client (make-hermes-dashboard-transport-client
                   :callback (lambda (event) (push event events)))))
      (hermes-dashboard-transport--handle-frame
       client (hermes-dashboard-transport--encode-frame
               '((jsonrpc . "2.0")
                 (method . "event")
                 (params . ((type . "session.info")
                            (session_id . "sid")
                            (payload . ((model . "gpt-5.5")
                                        (provider . "openai-codex")
                                        (profile_name . "planner")
                                        (cwd . "/srv/remote-project")
                                        (running . t)
                                        (reasoning_effort . "high")
                                        (service_tier . "ultrafast")
                                        (fast . t)
                                        (yolo . :false)
                                        (goal . ((status . "active")
                                                 (running . t)
                                                 (turns_used . 3)
                                                 (max_turns . 20)))
                                        (usage . ((context_used . 45000)
                                                  (context_max . 200000)
                                                  (context_percent . 22)))))))))))
    (let ((event (car events)))
      (should (eq (plist-get event :type) 'status))
      (should (equal (plist-get event :event) "session.info"))
      (should (equal (plist-get event :session-id) "sid"))
      (should (equal (plist-get event :status) "running"))
      (should (eq (plist-get event :running) t))
      (should (equal (plist-get event :model) "gpt-5.5"))
      (should (equal (plist-get event :agent-name) "planner"))
      (should (equal (plist-get event :cwd) "/srv/remote-project"))
      (should (equal (plist-get event :reasoning-effort) "high"))
      (should (eq (plist-get event :fast) t))
      (should (equal (plist-get event :service-tier) "ultrafast"))
      (should (plist-member event :yolo))
      (should-not (plist-get event :yolo))
      (should (equal (plist-get event :goal)
                     '(:status "active" :running t
                               :turns-used 3 :max-turns 20)))
      (should (equal (plist-get event :context) '(:used 45000 :max 200000 :percent 22)))
      (should (equal (plist-get event :content)
                     "Session ready: gpt-5.5 via openai-codex")))))

(ert-deftest hermes-transport-dashboard-normalizes-goal-change ()
  "Structured goal changes stay out of generic transcript status handling."
  (let ((event (car (hermes-test--dashboard-events
                     '("goal.changed" .
                       ((goal . ((status . "active")
                                 (running . t)
                                 (turns_used . 4)
                                 (max_turns . 20)))))))))
    (should (eq (plist-get event :type) 'goal))
    (should (equal (plist-get event :goal)
                   '(:status "active" :running t
                             :turns-used 4 :max-turns 20)))))

(ert-deftest hermes-transport-dashboard-session-info-preserves-idle-state ()
  "A false running field remains distinguishable from an absent field."
  (let ((event (car (hermes-test--dashboard-events
                     '("session.info" . ((running . :false)))))))
    (should (equal (plist-get event :status) "ready"))
    (should (plist-member event :running))
    (should-not (plist-get event :running))))

(ert-deftest hermes-transport-dashboard-normalizes-reasoning-events ()
  "`reasoning.delta' becomes commentary; `thinking.delta' becomes a `thinking' event."
  (let (events)
    (let ((client (make-hermes-dashboard-transport-client
                   :callback (lambda (event) (push event events)))))
      (dolist (type '("reasoning.delta" "thinking.delta"))
        (hermes-dashboard-transport--handle-frame
         client (hermes-dashboard-transport--encode-frame
                 `((jsonrpc . "2.0")
                   (method . "event")
                   (params . ((type . ,type)
                              (session_id . "sid")
                              (payload . ((text . "inspect first"))))))))))
    (let ((events (nreverse events)))
      (should (equal (mapcar (lambda (event) (plist-get event :type)) events)
                     '(commentary thinking)))
      (should (equal (mapcar (lambda (event) (plist-get event :event)) events)
                     '("reasoning.delta" "thinking.delta")))
      (should (equal (mapcar (lambda (event) (plist-get event :session-id))
                             events)
                     '("sid" "sid")))
      (should (equal (mapcar (lambda (event) (plist-get event :content))
                             events)
                     '("inspect first" "inspect first"))))))

(ert-deftest hermes-transport-dashboard-normalizes-subagent-events ()
  (let (events)
    (let ((client (make-hermes-dashboard-transport-client
                   :callback (lambda (event) (push event events)))))
      (dolist (spec '(("subagent.thinking"
                       ((subagent_id . "sa-1")
                        (text . "(°ロ°) brainstorming...")))
                      ("subagent.tool"
                       ((subagent_id . "sa-1")
                        (delegation_id . "deleg_1")
                        (tool_name . "terminal")
                        (tool_preview . "git status")
                        (text . "git status")))
                      ("subagent.progress"
                       ((subagent_id . "sa-1")
                        (text . "🔀 terminal, read_file")))
                      ("subagent.complete"
                       ((subagent_id . "sa-1")
                        (status . "completed")
                        (summary . "no merge recommended")))))
        (pcase-let ((`(,type ,payload) spec))
          (hermes-dashboard-transport--handle-frame
           client (hermes-dashboard-transport--encode-frame
                   `((jsonrpc . "2.0")
                     (method . "event")
                     (params . ((type . ,type)
                                (session_id . "sid")
                                (payload . ,payload)))))))))
    (pcase-let ((`(,thinking ,tool ,progress ,complete) (nreverse events)))
      (should (eq (plist-get thinking :type) 'commentary))
      (should (equal (plist-get thinking :event) "subagent.thinking"))
      (should (equal (plist-get thinking :subagent-id) "sa-1"))
      (should (equal (plist-get thinking :content)
                     "(°ロ°) brainstorming..."))
      (should (eq (plist-get tool :type) 'tool))
      (should (equal (plist-get tool :event) "subagent.tool"))
      (should (equal (plist-get tool :name) "terminal"))
      (should (equal (plist-get tool :status) "running"))
      (should (equal (plist-get tool :preview) "git status"))
      (should (equal (plist-get tool :subagent-id) "sa-1"))
      (should (equal (plist-get tool :delegation-id) "deleg_1"))
      (should (eq (plist-get progress :type) 'progress))
      (should (equal (plist-get progress :content)
                     "🔀 terminal, read_file"))
      (should (equal (plist-get progress :subagent-id) "sa-1"))
      (should (eq (plist-get complete :type) 'status))
      (should (equal (plist-get complete :status) "completed"))
      (should (equal (plist-get complete :content)
                     "no merge recommended")))))

(ert-deftest hermes-transport-dashboard-normalizes-tool-payloads-and-inline-diff ()
  (let (events)
    (let ((client (make-hermes-dashboard-transport-client
                  :callback (lambda (event) (push event events))))
          (inline-diff "--- a/file.txt\n+++ b/file.txt\n@@ -1 +1 @@\n-old\n+new\n"))
      (hermes-dashboard-transport--handle-frame
       client (hermes-dashboard-transport--encode-frame
               '((jsonrpc . "2.0")
                 (method . "event")
                 (params . ((type . "tool.start")
                            (session_id . "sid")
                            (payload . ((tool_id . "tool-1")
                                        (name . "terminal")
                                        (context . "running make test")
                                        (args_text . "make test"))))))))
      (hermes-dashboard-transport--handle-frame
       client (hermes-dashboard-transport--encode-frame
               `((jsonrpc . "2.0")
                 (method . "event")
                 (params . ((type . "tool.complete")
                            (session_id . "sid")
                            (payload . ((tool_id . "tool-1")
                                        (name . "terminal")
                                        (summary . "updated file")
                                        (result_text . "ok")
                                        (inline_diff . ,inline-diff)
                                        (duration_s . 1.2))))))))
      (pcase-let ((`(,start ,complete ,diff) (nreverse events)))
        (should (eq (plist-get start :type) 'tool))
        (should (equal (plist-get start :preview) "running make test"))
        (should (equal (plist-get start :args) "make test"))
        (should (eq (plist-get complete :type) 'tool))
        (should (equal (plist-get complete :preview) "updated file"))
        (should (equal (plist-get complete :summary) "updated file"))
        (should (equal (plist-get complete :result-text) "ok"))
        (should (equal (plist-get complete :duration) 1.2))
        (should (eq (plist-get diff :type) 'diff))
        (should (equal (plist-get diff :session-id) "sid"))
        (should (equal (plist-get diff :content) inline-diff))))))

(ert-deftest hermes-transport-dashboard-tool-generating-is-header-thinking ()
  "`tool.generating' becomes a header-only thinking hint naming the tool."
  (let ((event (car (hermes-test--dashboard-events
                     '("tool.generating" . ((name . "skill_view")))))))
    (should (eq (plist-get event :type) 'thinking))
    (should (equal (plist-get event :content) "Calling skill_view"))))

(ert-deftest hermes-transport-dashboard-progress-events ()
  "`browser.progress' and `preview.restart.progress' become progress events."
  (pcase-let ((`(,browser ,preview)
               (hermes-test--dashboard-events
                '("browser.progress" . ((message . "Navigating to example.com")
                                        (level . "info")))
                '("preview.restart.progress" . ((task_id . "t1")
                                                (text . "Restarting preview"))))))
    (should (eq (plist-get browser :type) 'progress))
    (should (equal (plist-get browser :content) "Navigating to example.com"))
    (should (eq (plist-get preview :type) 'progress))
    (should (equal (plist-get preview :content) "Restarting preview"))))

(ert-deftest hermes-transport-dashboard-status-fallback-uses-text-then-label ()
  "Unclassified events become status lines: payload text, else a derived label."
  (pcase-let ((`(,complete ,unknown)
               (hermes-test--dashboard-events
                '("preview.restart.complete" . ((task_id . "t1")
                                                (text . "Preview ready")))
                '("unknown.widget.request" . ((request_id . "r1"))))))
    (should (eq (plist-get complete :type) 'status))
    (should (equal (plist-get complete :content) "Preview ready"))
    ;; No text payload, so the event name is prettified into the body.
    (should (eq (plist-get unknown :type) 'status))
    (should (equal (plist-get unknown :content) "Unknown Widget Request"))))

(ert-deftest hermes-transport-dashboard-background-complete-event ()
  "`background.complete' becomes a `background' event with task id and response."
  (let ((event (car (hermes-test--dashboard-events
                     '("background.complete" . ((task_id . "bg_abc123")
                                                (text . "Yes, x_search is available.")))))))
    (should (eq (plist-get event :type) 'background))
    (should (equal (plist-get event :task-id) "bg_abc123"))
    (should (equal (plist-get event :content) "Yes, x_search is available."))))

(ert-deftest hermes-transport-dashboard-unmapped-event-renders-not-unknown ()
  "A gateway event the client never heard of still renders as a labelled line.
This is the contract that replaces hand-mirroring every event name: an invented
`future.thing' is displayed, never surfaced as an Unknown error."
  (let ((event (car (hermes-test--dashboard-events
                     '("future.thing" . ((text . "hello from the future")))))))
    (should (eq (plist-get event :type) 'status))
    (should-not (eq (plist-get event :type) 'unknown))
    (should (equal (plist-get event :content) "hello from the future"))))

(ert-deftest hermes-transport-dashboard-generic-events-support-object-forms ()
  "Generic frames preserve session identity across supported object forms."
  (let* ((alist-frame
          '((params . ((type . "subagent.progress")
                       (session_id . "sid")
                       (payload . ((text . "hello")))))))
         (plist-frame
          '(:params (:type "subagent.progress" :session_id "sid"
                    :payload (:text "hello"))))
         (hash-frame
          (json-parse-string
           "{\"params\":{\"type\":\"subagent.progress\",\"session_id\":\"sid\",\"payload\":{\"text\":\"hello\"}}}"
           :object-type 'hash-table)))
    (dolist (frame (list alist-frame plist-frame hash-frame))
      (let ((event (car (hermes-dashboard-transport--normalize-event-frame
                         frame))))
        (should (eq (plist-get event :type) 'progress))
        (should (equal (plist-get event :session-id) "sid"))
        (should (equal (plist-get event :content) "hello"))))))

(ert-deftest hermes-transport-dashboard-drops-voice-and-skin-events ()
  "Voice and skin events are dropped, not surfaced as Unknown events."
  (should-not (hermes-test--dashboard-events
               '("voice.status" . ((state . "listening")))
               '("voice.transcript" . ((text . "hello")))
               '("skin.changed" . ((name . "dark"))))))

(ert-deftest hermes-transport-normalizes-legacy-events ()
  (should (equal (hermes-transport-normalize-event
                  '(:type delta :content "hello"))
                 '(:type delta :content "hello")))
  (should (equal (hermes-transport-normalize-event '(:type done))
                 '(:type done)))
  (should (equal (hermes-transport-normalize-event
                  '(:type error :content "boom"))
                 '(:type error :content "boom"))))

(ert-deftest hermes-transport-normalizes-progress-status-tool-commentary ()
  (let ((progress (hermes-transport-normalize-event
                   '((event . "tool.progress")
                     (tool_name . "terminal")
                     (delta . "running make test"))))
        (status (car (hermes-transport-parse-events
                      "event: run.started\ndata: {\"run_id\":\"r1\",\"status\":\"running\"}\n\n")))
        (tool (hermes-transport-normalize-event
               '((event . "tool.started")
                 (tool . "read_file")
                 (preview . "AGENTS.md")
                 (args . ((path . "AGENTS.md"))))))
        (hermes-tool (car (hermes-transport-parse-events
                           (concat "event: hermes.tool.progress\n"
                                   "data: {\"tool\":\"terminal\","
                                   "\"label\":\"Running make test\","
                                   "\"toolCallId\":\"call-1\","
                                   "\"status\":\"running\"}\n\n"))))
        (commentary (hermes-transport-normalize-event
                     '((event . "reasoning.available")
                       (text . "I'll inspect the repo first.")))))
    (should (eq (plist-get progress :type) 'progress))
    (should (equal (plist-get progress :event) "tool.progress"))
    (should (equal (plist-get progress :name) "terminal"))
    (should (equal (plist-get progress :content) "running make test"))
    (should (eq (plist-get status :type) 'status))
    (should (equal (plist-get status :event) "run.started"))
    (should (equal (plist-get status :run-id) "r1"))
    (should (equal (plist-get status :status) "running"))
    (should (eq (plist-get tool :type) 'tool))
    (should (equal (plist-get tool :name) "read_file"))
    (should (equal (plist-get tool :status) "started"))
    (should (equal (plist-get tool :preview) "AGENTS.md"))
    (should (equal (plist-get tool :args) '((path . "AGENTS.md"))))
    (should (eq (plist-get hermes-tool :type) 'tool))
    (should (equal (plist-get hermes-tool :event) "hermes.tool.progress"))
    (should (equal (plist-get hermes-tool :name) "terminal"))
    (should (equal (plist-get hermes-tool :status) "running"))
    (should (equal (plist-get hermes-tool :preview) "Running make test"))
    (should (equal (plist-get hermes-tool :tool-call-id) "call-1"))
    (should (eq (plist-get commentary :type) 'commentary))
    (should (equal (plist-get commentary :content)
                   "I'll inspect the repo first."))))

(ert-deftest hermes-transport-normalizes-hermes-agent-tool-events ()
  (let ((chunk (hermes-transport-normalize-event
                '((type . "ToolCallChunk")
                  (tool_name . "read_file")
                  (preview . "AGENTS.md")
                  (index . 2)
                  (args . ((path . "AGENTS.md"))))))
        (finished (hermes-transport-normalize-event
                   '((type . "ToolCallFinished")
                     (tool_name . "read_file")
                     (duration . 1.2)
                     (ok . t)
                     (index . 2))))
        (failed (hermes-transport-normalize-event
                 '((type . "ToolCallFinished")
                   (tool_name . "terminal")
                   (duration . 0.1)
                   (ok . nil)
                   (index . 3)))))
    (should (eq (plist-get chunk :type) 'tool))
    (should (equal (plist-get chunk :event) "ToolCallChunk"))
    (should (equal (plist-get chunk :name) "read_file"))
    (should (equal (plist-get chunk :status) "running"))
    (should (equal (plist-get chunk :preview) "AGENTS.md"))
    (should (equal (plist-get chunk :index) 2))
    (should (equal (plist-get chunk :args) '((path . "AGENTS.md"))))
    (should (equal (plist-get finished :status) "completed"))
    (should (equal (plist-get finished :duration) 1.2))
    (should (equal (plist-get finished :index) 2))
    (should (equal (plist-get failed :status) "failed"))))

(ert-deftest hermes-transport-parses-sse-and-preserves-plain-text ()
  (let ((events (hermes-transport-parse-events
                 (concat "event: assistant.delta\n"
                         "data: {\"delta\":\"hello\"}\n\n"
                         "data: {\"event\":\"done\"}\n\n"))))
    (should (equal (mapcar (lambda (event) (plist-get event :type)) events)
                   '(delta done)))
    (should (equal (plist-get (car events) :content) "hello")))
  (should (equal (hermes-transport-parse-events "plain CLI output")
                 '((:type delta :content "plain CLI output"))))
  (should (equal (hermes-transport-parse-events "running" "tool.progress")
                 '((:type progress :event "tool.progress" :content "running"))))
  (should (equal (hermes-transport-parse-events ": keepalive\n\n")
                 nil))
  (should (equal (hermes-transport-parse-events "{\"answer\":42}")
                 '((:type delta :content "{\"answer\":42}")))))

(ert-deftest hermes-transport-handles-unknown-and-invalid-events ()
  (let* ((raw '((event . "alien.signal") (payload . 1)))
         (unknown (hermes-transport-normalize-event raw))
         (invalid (hermes-transport-normalize-event '(:content "missing type")))
         (message-error (hermes-transport-normalize-event
                         '((event . "error") (message . "boom"))))
         (response-error (hermes-transport-normalize-event
                          '((type . "response.failed")
                            (response . ((error . ((message . "bad request"))))))))
         (bad-json (car (hermes-transport-parse-events
                         "{\"type\": \"status\""))))
    (should (eq (plist-get unknown :type) 'unknown))
    (should (equal (plist-get unknown :event) "alien.signal"))
    (should (equal (plist-get unknown :raw) raw))
    (should (eq (plist-get invalid :type) 'error))
    (should (string-match-p "Invalid Hermes transport event"
                            (plist-get invalid :content)))
    (should (equal (plist-get message-error :content) "boom"))
    (should (equal (plist-get response-error :content) "bad request"))
    (should (eq (plist-get bad-json :type) 'error))
    (should (string-match-p "Invalid Hermes transport JSON"
                            (plist-get bad-json :content)))))

(ert-deftest hermes-transport-normalizes-message-start-as-status ()
  (let ((event (hermes-transport-normalize-event
                '((event . "message.start")
                  (session_id . "sid-live")))))
    (should (eq (plist-get event :type) 'status))
    (should (equal (plist-get event :event) "message.start"))
    (should (equal (plist-get event :session-id) "sid-live"))
    (should (equal (plist-get event :status) "started"))
    (should (hermes-chat--active-status-p (plist-get event :status)))))

(ert-deftest hermes-transport-normalizes-message-start-underscore-as-status ()
  (let ((event (hermes-transport-normalize-event
                '((event . "message_start")
                  (session_id . "sid-live")))))
    (should (eq (plist-get event :type) 'status))
    (should (equal (plist-get event :event) "message_start"))
    (should (equal (plist-get event :session-id) "sid-live"))
    (should (equal (plist-get event :status) "started"))))

(ert-deftest hermes-transport-dashboard-normalizes-message-start-as-status ()
  (let (events)
    (let ((client (make-hermes-dashboard-transport-client
                   :callback (lambda (event) (push event events)))))
      (hermes-dashboard-transport--handle-frame
       client (hermes-dashboard-transport--encode-frame
               '((jsonrpc . "2.0")
                 (method . "event")
                 (params . ((type . "message.start")
                            (session_id . "sid-live")))))))
    (let ((event (car events)))
      (should (eq (plist-get event :type) 'status))
      (should (equal (plist-get event :event) "message.start"))
      (should (equal (plist-get event :session-id) "sid-live"))
      (should (equal (plist-get event :status) "started"))
      (should (hermes-chat--active-status-p (plist-get event :status))))))

(ert-deftest hermes-transport-dashboard-secret-list-tolerates-malformed ()
  "Secret collection filters strings and never aborts on a malformed slot."
  (should (equal '("a" "b")
                 (hermes-dashboard-transport--secret-list '("a" "" nil 7 "b"))))
  ;; An improper list is what `append' builds when the secrets slot holds a
  ;; bare string (e.g. a stale struct); it must not signal.
  (should (equal '("tok" "sid")
                 (hermes-dashboard-transport--secret-list '("tok" . "sid"))))
  (should (equal '("tok") (hermes-dashboard-transport--secret-list "tok")))
  (should-not (hermes-dashboard-transport--secret-list nil)))

(ert-deftest hermes-transport-dashboard-stop-tolerates-teardown-errors ()
  "Stop never throws and still closes resources when a teardown step errors."
  (let (closed deleted)
    (cl-letf (((symbol-function 'websocket-close)
               (lambda (ws) (setq closed ws)))
              ((symbol-function 'delete-process)
               (lambda (p) (setq deleted p)))
              ((symbol-function 'hermes-dashboard-transport--reject-pending-requests)
               (lambda (&rest _) (error "boom"))))
      (let ((client (make-hermes-dashboard-transport-client
                     :process 'fake-process
                     :websocket 'fake-websocket
                     :pending (make-hash-table :test #'equal))))
        (should (hermes-dashboard-transport-stop client))
        (should (eq closed 'fake-websocket))
        (should (eq deleted 'fake-process))
        (should-not (hermes-dashboard-transport-client-websocket client))
        (should-not (hermes-dashboard-transport-client-process client))))))

(ert-deftest hermes-transport-dashboard-parse-url-host-and-port ()
  "Dashboard URL parsing yields host and effective port."
  (should (equal '(:host "127.0.0.1" :port 9119)
                 (hermes-dashboard-transport--parse-url "http://127.0.0.1:9119")))
  (should (equal '(:host "example.test" :port 443)
                 (hermes-dashboard-transport--parse-url "https://example.test/hermes"))))

(ert-deftest hermes-transport-dashboard-url-drives-remote-attach ()
  "A non-loopback `hermes-dashboard-transport-url' attaches remotely."
  (let (opened-url)
    (let ((hermes-dashboard-transport-url "http://100.64.0.10:9119")
          (hermes-dashboard-transport-start-mode 'auto)
          (hermes-dashboard-transport-remote-auth-method 'token)
          (hermes-dashboard-transport-ready-timeout nil)
          (hermes-dashboard-transport-make-process-function
           (lambda (&rest _) (error "remote attach must not spawn")))
          (hermes-dashboard-transport-websocket-open-function
           (lambda (url _client) (setq opened-url url) 'fake-websocket)))
      (hermes-dashboard-transport-start :token "remote-token" :callback #'ignore)
      (should (equal opened-url
                     "ws://100.64.0.10:9119/api/ws?token=remote-token")))))

(ert-deftest hermes-transport-dashboard-forced-loopback-retains-configured-url ()
  "Forced remote loopback uses the configured scheme and prefix for dial and key."
  (dolist (host '("localhost" "127.0.0.1" "[::1]"))
    (dolist (selection '(keyword option))
      (let* ((hermes-dashboard-transport-url
              (format "https://%s:9443/hermes" host))
             (hermes-dashboard-transport-start-mode
              (if (eq selection 'option) 'remote 'auto))
             (hermes-dashboard-transport-remote-auth-method 'token)
             (hermes-dashboard-transport-ready-timeout nil)
             (hermes-dashboard-transport--clients (make-hash-table :test #'equal))
             (args (when (eq selection 'keyword) '(:start-mode remote)))
             opened-url
             (hermes-dashboard-transport-make-process-function
              (lambda (&rest _) (ert-fail "Remote attach must not spawn")))
             (hermes-dashboard-transport-websocket-open-function
              (lambda (url _client) (setq opened-url url) 'fake-websocket)))
        (let ((client (apply #'hermes-dashboard-transport-acquire
                             :token "remote-token" args)))
          (should (equal (hermes-dashboard-transport-client-base-url client)
                         hermes-dashboard-transport-url))
          (should (eq (gethash hermes-dashboard-transport-url
                              hermes-dashboard-transport--clients)
                      client))
          (should (equal (hermes-dashboard-transport-client-endpoint-key client)
                         hermes-dashboard-transport-url))
          (should (equal opened-url
                         (format "wss://%s:9443/hermes/api/ws?token=remote-token"
                                 host))))))))

(ert-deftest hermes-transport-dashboard-auto-loopback-still-spawns ()
  "A loopback URL does not force remote attachment in auto mode."
  (let ((hermes-dashboard-transport-url "https://localhost:9443/hermes")
        (hermes-dashboard-transport-start-mode 'auto)
        spawned)
    (cl-letf (((symbol-function 'hermes-dashboard-transport--start-spawn)
               (lambda (&rest args) (setq spawned args))))
      (hermes-dashboard-transport-start)
      (should (equal (plist-get spawned :host) "localhost"))
      (should (= (plist-get spawned :port) 9443))
      (should (equal (hermes-dashboard-transport--endpoint-key)
                     '(spawn "localhost" 9443))))))

(ert-deftest hermes-transport-dashboard-remote-start-contains-throwing-callback ()
  "A failing legacy callback cannot strand remote startup before socket open."
  :tags '(candidate-4a)
  (let ((hermes-dashboard-transport-ready-timeout nil)
        client opened (callback-count 0))
    (let ((hermes-dashboard-transport-websocket-open-function
           (lambda (_url _client) (setq opened t) 'fake-websocket)))
      ;; `with-demoted-errors' deliberately honors `debug-on-error'.  ERT
      ;; 29.1 enables that debugger even for handled errors; exercise normal
      ;; callback containment, leaving the assertions outside this binding.
      (let ((debug-on-error nil))
        (setq client
              (hermes-dashboard-transport--start-remote
               :host "dash.example" :port 443 :remote-url "https://dash.example"
               :remote-auth-method 'token :token "secret"
               :callback (lambda (_event)
                           (cl-incf callback-count)
                           (error "consumer failed")))))
      (should (> callback-count 0))
      (should opened)
      (should (eq (hermes-dashboard-transport-client-websocket client)
                  'fake-websocket))
      (let ((before callback-count))
        (let ((debug-on-error nil))
          (hermes-dashboard-transport--handle-frame
           client '((jsonrpc . "2.0") (method . "event")
                    (params . ((type . "gateway.ready"))))))
        (should (> callback-count before)))
      (should (eq (hermes--promise-state
                   (hermes-dashboard-transport-client-ready-promise client))
                  'resolved))
      (should-not (hermes-dashboard-transport-client-stopping-p client)))))

(ert-deftest hermes-transport-dashboard-message-complete-carries-usage ()
  "A `message.complete' event carries input/output token usage."
  (let* ((frame '((jsonrpc . "2.0") (method . "event")
                  (params . ((type . "message.complete")
                             (payload . ((status . "complete")
                                         (usage . ((input . 1200)
                                                   (output . 340)))))))))
         (event (car (hermes-dashboard-transport--normalize-event-frame frame))))
    (should (eq (plist-get event :type) 'done))
    (should (equal (plist-get event :usage) '(:input 1200 :output 340)))))

(ert-deftest hermes-transport-dashboard-message-complete-carries-warning ()
  "A `message.complete' event carries its history-desync warning."
  (let* ((frame '((jsonrpc . "2.0") (method . "event")
                  (params . ((type . "message.complete")
                             (payload . ((status . "complete")
                                         (warning . "not saved to history")))))))
         (event (car (hermes-dashboard-transport--normalize-event-frame frame))))
    (should (equal (plist-get event :warning) "not saved to history"))))

(ert-deftest hermes-transport-history-projection-prefers-present-display-fields ()
  "Present display fields win even when null; absent ones fall back; hidden is nil."
  (should-not (hermes-transport-history-projection
               '((role . "user") (content . "x") (display_kind . "hidden"))))
  (should (equal (hermes-transport-history-projection
                  '((role . "assistant") (content . "raw") (display_content)
                    (reasoning . "raw") (display_reasoning)
                    (display_commentary . [" "])))
                 '(:content "" :commentary nil :reasoning "")))
  (should (equal (hermes-transport-history-projection
                  '((role . "user") (content . [((type . "text") (text . "a"))
                                                ((type . "image_url"))])))
                 '(:content "a\n[image_url]" :commentary nil :reasoning "")))
  (should (equal (plist-get (hermes-transport-history-projection
                             '((role . "assistant") (text . "t")
                               (reasoning_details . [((summary . "why"))])))
                            :reasoning)
                 "why")))

(ert-deftest hermes-transport-history-text-joins-public-commentary ()
  "Commentary precedes the reply, but not when it only repeats the reply."
  (should (equal (hermes-transport-history-text
                  '(:content "Done." :commentary ("Checking." "Reading.")))
                 "Checking.\n\nReading.\n\nDone."))
  (should (equal (hermes-transport-history-text
                  '(:content "Checking.\nDone." :commentary ("Checking." "Done.")))
                 "Checking.\nDone."))
  (should (equal (hermes-transport-history-text '(:content "" :commentary ("Only.")))
                 "Only.")))

(ert-deftest hermes-transport-dashboard-message-complete-carries-transformed ()
  "Only a true `response_transformed' marks the final as a replacement."
  (dolist (case '((t . t) (:false . nil) (nil . nil)))
    (let* ((frame `((jsonrpc . "2.0") (method . "event")
                    (params . ((type . "message.complete")
                               (payload . ((status . "complete") (text . "Final")
                                           (response_transformed . ,(car case))))))))
           (event (car (hermes-dashboard-transport--normalize-event-frame frame))))
      (should (eq (plist-get event :response-transformed) (cdr case))))))

(ert-deftest hermes-transport-normalizes-terminal-read-request ()
  "A `terminal.read.request' becomes a prompt-request status event."
  (let* ((frame '((jsonrpc . "2.0") (method . "event")
                  (params . ((type . "terminal.read.request")
                             (session_id . "sid")
                             (payload . ((request_id . "req-tr")
                                         (start . 0)
                                         (count . 10)))))))
         (event (car (hermes-dashboard-transport--normalize-event-frame frame))))
    (should (eq (plist-get event :type) 'status))
    (should (plist-get event :prompt-request-p))
    (should (equal (plist-get event :prompt-type) "terminal"))
    (should (equal (plist-get event :status) "requested"))
    (should (equal (plist-get event :request-id) "req-tr"))
    (should (equal (plist-get event :start) 0))
    (should (equal (plist-get event :count) 10))))

(ert-deftest hermes-transport-normalizes-batch-clarify-request ()
  "A batched clarify request preserves questions and locked answers."
  (let* ((questions
          '(((qid . "q0") (question . "Pick one")
             (choices . ["First" "Second"]) (multi_select . :json-false))
            ((qid . "q1") (question . "Pick several")
             (choices . ["Alpha" "Beta"]) (multi_select . t))))
         (answers '((q0 . "CUSTOM-LOCKED-ANSWER")))
         (frame `((jsonrpc . "2.0") (method . "event")
                  (params . ((type . "clarify.request")
                             (session_id . "sid")
                             (payload . ((request_id . "req-batch")
                                         (questions . ,questions)
                                         (answers . ,answers)))))))
         (event (car (hermes-dashboard-transport--normalize-event-frame frame))))
    (should (equal (plist-get event :questions) questions))
    (should (equal (plist-get event :answers) answers))
    (should (string-match-p "Pick one" (plist-get event :content)))
    (should (string-match-p "Answered: CUSTOM-LOCKED-ANSWER"
                            (plist-get event :content)))
    (should (string-match-p "Pick several" (plist-get event :content)))))

(ert-deftest hermes-transport-normalizes-terminal-read-request-no-params ()
  "A `terminal.read.request' without start/count omits those fields."
  (let* ((frame '((jsonrpc . "2.0") (method . "event")
                  (params . ((type . "terminal.read.request")
                             (session_id . "sid")
                             (payload . ((request_id . "req-tr2")))))))
         (event (car (hermes-dashboard-transport--normalize-event-frame frame))))
    (should (eq (plist-get event :type) 'status))
    (should (plist-get event :prompt-request-p))
    (should (equal (plist-get event :prompt-type) "terminal"))
    (should (equal (plist-get event :request-id) "req-tr2"))
    (should-not (plist-member event :start))
    (should-not (plist-member event :count))))

(ert-deftest hermes-transport-normalizes-secret-expiry ()
  "A `secret.expire' becomes an owned prompt-expiry status event."
  (let* ((frame '((jsonrpc . "2.0") (method . "event")
                  (params . ((type . "secret.expire")
                             (session_id . "sid")
                             (payload . ((request_id . "req-secret")))))))
         (event (car (hermes-dashboard-transport--normalize-event-frame frame))))
    (should (eq (plist-get event :type) 'status))
    (should (plist-get event :prompt-expire-p))
    (should (equal (plist-get event :prompt-type) "secret"))
    (should (equal (plist-get event :status) "expired"))
    (should (equal (plist-get event :session-id) "sid"))
    (should (equal (plist-get event :request-id) "req-secret"))
    (should (equal (plist-get event :content) "Secret request expired"))))

(ert-deftest hermes-transport-dashboard-normalizes-notification-metadata ()
  "notification.show carries level/kind/ttl/key/id; warning levels prefix the text."
  (let (events)
    (let ((client (make-hermes-dashboard-transport-client
                   :callback (lambda (event) (push event events)))))
      (hermes-dashboard-transport--handle-frame
       client (hermes-dashboard-transport--encode-frame
               '((jsonrpc . "2.0") (method . "event")
                 (params . ((type . "notification.show")
                            (session_id . "sid")
                            (payload . ((text . "credits low")
                                        (level . "warning")
                                        (kind . "credits")
                                        (ttl_ms . 5000)
                                        (key . "credits")
                                        (id . "n1"))))))))
      (hermes-dashboard-transport--handle-frame
       client (hermes-dashboard-transport--encode-frame
               '((jsonrpc . "2.0") (method . "event")
                 (params . ((type . "notification.clear")
                            (session_id . "sid")
                            (payload . ((key . "credits")))))))))
    (let ((show (cadr events))
          (clear (car events)))
      (should (equal (plist-get show :content) "[warning] credits low"))
      (should (equal (plist-get show :level) "warning"))
      (should (equal (plist-get show :kind) "credits"))
      (should (equal (plist-get show :ttl-ms) 5000))
      (should (equal (plist-get show :notification-key) "credits"))
      (should (equal (plist-get show :notification-id) "n1"))
      (should (equal (plist-get clear :event) "notification.clear"))
      (should (equal (plist-get clear :notification-key) "credits")))))

(ert-deftest hermes-transport-dashboard-async-http-error-surfaces-detail ()
  "An url.el `http' status error rejects with the backend JSON detail.
url.el flags every 4xx/5xx via the callback status; the useless
\"peculiar error: N\" must not mask the body's detail message."
  (let (rejection)
    (with-temp-buffer
      (insert "HTTP/1.1 409 Conflict\r\n"
              "Content-Type: application/json\r\n\r\n"
              "{\"detail\": \"cannot reclaim t_x: not in a claimable state\"}")
      (let ((promise (hermes--promise-make)))
        (hermes-dashboard-transport--settle-http-response
         promise (list :error '(error http 409)) (current-buffer)
         "http://safe.test/api" nil)
        (hermes--promise-then promise #'ignore
                              (lambda (reason) (setq rejection reason)))))
    (should (= (nth 2 rejection) 409))
    (setq rejection (hermes-dashboard-transport--redact-secret rejection))
    (should (string-match-p "not in a claimable state" rejection))
    (should (string-match-p "HTTP 409" rejection))
    (should-not (string-match-p "peculiar" rejection))))

(ert-deftest hermes-transport-dashboard-async-connection-error-still-rejects ()
  "A non-http url.el error keeps the direct rejection path."
  (let (rejection)
    (with-temp-buffer
      (let ((promise (hermes--promise-make)))
        (hermes-dashboard-transport--settle-http-response
         promise (list :error '(error connection-failed "refused"))
         (current-buffer) "http://safe.test/api" nil)
        (hermes--promise-then promise #'ignore
                              (lambda (reason) (setq rejection reason)))))
    (should (string-match-p "request failed at http://safe.test/api" rejection))))

(ert-deftest hermes-transport-dashboard-stop-cancels-cold-start-retry ()
  "A retry captured before stop cannot open another WebSocket afterward."
  (let (scheduled client (opens 0))
    (cl-letf (((symbol-function 'hermes-dashboard-transport--generate-token)
               (lambda () "token"))
              ((symbol-function 'hermes-dashboard-transport--pick-port)
               (lambda () 4567)))
      (let ((hermes-dashboard-transport-start-mode 'spawn)
            (hermes-dashboard-transport-ready-timeout nil)
            (hermes-dashboard-transport-connect-retries 2)
            (hermes-dashboard-transport-make-process-function
             (lambda (&rest _args) 'process))
            (hermes-dashboard-transport-websocket-open-function
             (lambda (&rest _args)
               (cl-incf opens)
               (error "not ready")))
            (hermes-dashboard-transport-schedule-function
             (lambda (_delay fn &rest args)
               (setq scheduled (cons fn args)))))
        (setq client (hermes-dashboard-transport-start))
        (should scheduled)
        (hermes-dashboard-transport-stop client)
        (setf (hermes-dashboard-transport-client-stopping-p client) nil)
        (apply (car scheduled) (cdr scheduled))
        (should (= opens 1))
        (should-not (hermes-dashboard-transport-client-websocket client))
        (should-not (hermes-dashboard-transport-client-process client))))))

(ert-deftest hermes-transport-dashboard-stop-ignores-late-remote-auth ()
  "Remote authentication completing after stop cannot open or arm a socket."
  (let ((auth-promise (hermes--promise-make)) opened scheduled client)
    (cl-letf (((symbol-function 'hermes-dashboard-transport--remote-auth-async)
               (lambda (&rest _args) auth-promise)))
      (let ((hermes-dashboard-transport-ready-timeout 5)
            (hermes-dashboard-transport-websocket-open-function
             (lambda (&rest _args) (setq opened t) 'websocket))
            (hermes-dashboard-transport-schedule-function
             (lambda (&rest args) (push args scheduled))))
        (setq client (hermes-dashboard-transport-start
                      :host "dash.example" :port 9119 :start-mode 'remote))
        (hermes-dashboard-transport-stop client)
        (hermes--promise-resolve
         auth-promise
         '(:token "token" :url "ws://dash.example/api/ws?token=token"
           :redacted-url "ws://dash.example/api/ws?token=<redacted>"
           :secrets ("token")))
        (should-not opened)
        (should-not scheduled)))))

(ert-deftest hermes-transport-dashboard-real-reusable-auth-redacts-aux-errors ()
  "Real spawn and explicit-token clients own every auxiliary redaction secret."
  :tags '(candidate-4a)
  (dolist (mode '(spawn token))
    (let* ((secret (format "%s-secret" mode)) client auth error-message)
      (let ((hermes-dashboard-transport-ready-timeout nil)
            (hermes-dashboard-transport-make-process-function
             (lambda (&rest _) 'process))
            (hermes-dashboard-transport-websocket-open-function
             (lambda (&rest _) 'chat-websocket)))
        (setq client
              (if (eq mode 'spawn)
                  (hermes-dashboard-transport--start-spawn
                   :host "127.0.0.1" :port 9119 :token secret)
                (hermes-dashboard-transport--start-remote
                 :host "dash.example" :port 443
                 :remote-url "https://dash.example"
                 :remote-auth-method 'token :token secret))))
      (cl-letf (((symbol-function 'hermes-dashboard-transport--remote-auth-async)
                 (lambda (&rest _) (ert-fail "reusable auth resolved afresh"))))
        (hermes--promise-then
         (hermes-dashboard-transport-capability-url-async :client client)
         (lambda (value) (setq auth value))))
      (cl-letf (((symbol-function 'hermes-dashboard-transport--require-websocket)
                 #'ignore)
                ((symbol-function 'websocket-open)
                 (lambda (_url &rest args)
                   (funcall (plist-get args :on-error)
                            nil 'error (concat "boom " secret))
                   'aux-websocket)))
        (hermes-dashboard-transport-open-websocket
         (plist-get auth :url) (plist-get auth :redacted-url)
         (plist-get auth :secrets)
         :on-error (lambda (message) (setq error-message message))))
      (should (member secret (hermes-dashboard-transport--client-secrets client)))
      (should error-message)
      (should-not (string-match-p (regexp-quote secret) error-message)))))

(ert-deftest hermes-transport-dashboard-client-secrets-cover-all-owners ()
  "Spawn token, resolver token, and active auth secrets are one redaction set."
  :tags '(candidate-4a)
  (let ((client (make-hermes-dashboard-transport-client
                 :token "spawn" :auth-token "resolver"
                 :secrets '("active"))))
    (should (equal (hermes-dashboard-transport--client-secrets client)
                   '("spawn" "resolver" "active")))))

(ert-deftest hermes-transport-dashboard-reconnect-ignores-startup-timeout ()
  "A stale startup timeout cannot terminate a fresh reconnect window."
  (let* ((ready (hermes--promise-make))
         (client (make-hermes-dashboard-transport-client
                  :host "127.0.0.1" :port 9119 :token "token"
                  :refcount 1 :websocket 'old-websocket
                  :ready-promise ready :callback #'ignore))
         scheduled
         (hermes-dashboard-transport-heartbeat-interval nil)
         (hermes-dashboard-transport-ready-timeout 15)
         (hermes-dashboard-transport-reconnect-max-attempts 3)
         (hermes-dashboard-transport-reconnect-base-delay 1)
         (hermes-dashboard-transport-reconnect-max-delay 1)
         (hermes-dashboard-transport-schedule-function
          (lambda (delay fn &rest args)
            (setq scheduled
                  (append scheduled (list (list delay fn args)))))))
    (hermes-dashboard-transport--arm-ready-timeout client)
    (hermes-dashboard-transport--handle-frame
     client '((jsonrpc . "2.0") (method . "event")
              (params . ((type . "gateway.ready")))))
    (hermes-dashboard-transport--handle-socket-down
     client "socket lost" 'old-websocket)
    (let ((startup-timeout (nth 0 scheduled))
          (reconnect-timeout (nth 1 scheduled)))
      (apply (nth 1 startup-timeout) (nth 2 startup-timeout))
      (should (hermes-dashboard-transport-client-reconnecting-p client))
      (should-not (hermes-dashboard-transport-client-stopping-p client))
      (apply (nth 1 reconnect-timeout) (nth 2 reconnect-timeout))
      (should (hermes-dashboard-transport-client-stopping-p client)))))

(ert-deftest hermes-transport-dashboard-reconnect-exhaustion-finalizes-client ()
  "Exhausted reconnects reject readiness and release all owned resources."
  (let* ((ready (hermes--promise-make)) rejected request-rejected closed deleted
         (key '(spawn "127.0.0.1" 9119))
         (pending (make-hash-table :test #'equal))
         (client (make-hermes-dashboard-transport-client
                  :endpoint-key key :refcount 1 :reconnecting-p t :reconnect-attempts 1
                  :ready-promise ready :websocket 'websocket :process 'process
                  :pending pending :callback #'ignore))
         (hermes-dashboard-transport-reconnect-max-attempts 1)
         (hermes-dashboard-transport-ready-timeout nil))
    (puthash "request"
             (list :method "prompt.submit"
                   :reject (lambda (reason) (setq request-rejected reason)))
             pending)
    (puthash key client hermes-dashboard-transport--clients)
    (hermes--promise-catch ready (lambda (reason) (setq rejected reason)))
    (cl-letf (((symbol-function 'websocket-close)
               (lambda (socket) (setq closed socket)))
              ((symbol-function 'delete-process)
               (lambda (process) (setq deleted process))))
      (hermes-dashboard-transport--reconnect-attempt client 1))
    (should rejected)
    (should request-rejected)
    (should (= (hash-table-count pending) 0))
    (should (eq closed 'websocket))
    (should (eq deleted 'process))
    (should-not (gethash key hermes-dashboard-transport--clients))))

(ert-deftest hermes-transport-dashboard-reconnect-abandonment-finalizes-client ()
  "A reconnect with no owners rejects readiness and releases its resources."
  (let* ((ready (hermes--promise-make)) rejected deleted
         (client (make-hermes-dashboard-transport-client
                  :refcount 0 :reconnecting-p t :ready-promise ready
                  :process 'process :pending (make-hash-table :test #'equal)
                  :callback #'ignore))
         (hermes-dashboard-transport-reconnect-max-attempts 3)
         (hermes-dashboard-transport-ready-timeout nil))
    (hermes--promise-catch ready (lambda (reason) (setq rejected reason)))
    (cl-letf (((symbol-function 'delete-process)
               (lambda (process) (setq deleted process))))
      (hermes-dashboard-transport--reconnect-attempt client 0))
    (should rejected)
    (should (eq deleted 'process))))

(ert-deftest hermes-transport-dashboard-session-routing-keeps-surviving-owner ()
  "Removing one duplicate session owner never broadcasts to another session."
  (let* ((client (make-hermes-dashboard-transport-client :callback #'ignore))
         a1-events a2-events b-events
         (a1 (hermes-dashboard-transport-subscribe
              client (lambda (event) (push event a1-events))))
         (a2 (hermes-dashboard-transport-subscribe
              client (lambda (event) (push event a2-events))))
         (b (hermes-dashboard-transport-subscribe
             client (lambda (event) (push event b-events)))))
    (hermes-dashboard-transport-subscribe-session client a1 "A")
    (hermes-dashboard-transport-subscribe-session client a2 "A")
    (hermes-dashboard-transport-subscribe-session client b "B")
    (hermes-dashboard-transport-unsubscribe client a2)
    (hermes-dashboard-transport--dispatch-event client '(:session-id "A"))
    (should (= (length a1-events) 1))
    (should-not a2-events)
    (should-not b-events)
    (hermes-dashboard-transport-unsubscribe client a1)
    (hermes-dashboard-transport--dispatch-event client '(:session-id "A"))
    (should-not b-events)))

(ert-deftest hermes-transport-dashboard-spawn-key-includes-endpoint ()
  "Distinct loopback dashboard endpoints never share a spawned client key."
  (should-not
   (equal (hermes-dashboard-transport--endpoint-key
           :host "127.0.0.1" :port 9119 :start-mode 'spawn)
          (hermes-dashboard-transport--endpoint-key
           :host "127.0.0.1" :port 9229 :start-mode 'spawn))))

(ert-deftest hermes-transport-dashboard-child-exit-detaches-before-callbacks ()
  "Child exit settles once and callback reacquisition gets a fresh client."
  (let ((hermes-dashboard-transport--clients (make-hash-table :test #'equal))
        (live t) process-plist scheduled old replacement reject-client events
        (opens 0) (spawns 0) (deletes 0))
    (with-temp-buffer
      (insert "token-secret\n[Errno 98] address already in use\n")
      (cl-letf (((symbol-function 'process-buffer) (lambda (_) (current-buffer)))
                ((symbol-function 'delete-process)
                 (lambda (process)
                   (cl-incf deletes)
                   (funcall (plist-get process-plist :sentinel) process "exited\n")))
                ((symbol-function 'hermes-dashboard-transport--generate-token)
                 (lambda () "token-secret")))
        (let ((hermes-dashboard-transport-process-live-p-function (lambda (_) live))
              (hermes-dashboard-transport-ready-timeout nil)
              (hermes-dashboard-transport-connect-retries 2)
              (hermes-dashboard-transport-make-process-function
               (lambda (&rest plist)
                 (setq process-plist plist live t)
                 (intern (format "child-%d" (cl-incf spawns)))))
              (hermes-dashboard-transport-websocket-open-function
               (lambda (&rest _)
                 (cl-incf opens)
                 (if (= spawns 1) (error "not ready") 'replacement-websocket)))
              (hermes-dashboard-transport-schedule-function
               (lambda (_delay fn &rest args) (setq scheduled (cons fn args)))))
          (setq old
                (hermes-dashboard-transport-acquire
                 :host "127.0.0.1" :port 4567 :start-mode 'spawn
                 :callback
                 (lambda (event)
                   (push event events)
                   (when (eq (plist-get event :type) 'error)
                     (setq replacement
                           (hermes-dashboard-transport-acquire
                            :host "127.0.0.1" :port 4567 :start-mode 'spawn))))))
          (puthash "handled"
                   (list :method "session.create"
                         :reject (lambda (_)
                                   (setq reject-client
                                         (hermes-dashboard-transport-acquire
                                          :host "127.0.0.1" :port 4567
                                          :start-mode 'spawn))))
                   (hermes-dashboard-transport-client-pending old))
          (puthash "unhandled" (list :method "config.get")
                   (hermes-dashboard-transport-client-pending old))
          (setq live nil)
          (funcall (plist-get process-plist :sentinel) 'child-1 "exited\n")
          (should (eq (hermes--promise-state
                       (hermes-dashboard-transport-client-ready-promise old))
                      'rejected))
          (should (and (not (eq replacement old)) (eq reject-client replacement)))
          (should (eq (gethash '(spawn "127.0.0.1" 4567)
                               hermes-dashboard-transport--clients)
                      replacement))
          (should (= (hash-table-count
                      (hermes-dashboard-transport-client-pending old)) 0))
          (apply (car scheduled) (cdr scheduled))
          (should (and (= opens 2) (= deletes 1)))
          (let ((text (format "%S" events)))
            (should (= (cl-count 'error events
                                 :key (lambda (event) (plist-get event :type))) 1))
            (should (string-match-p "address already in use" text))
            (should-not (string-match-p "token-secret" text))))))))

(ert-deftest hermes-transport-dashboard-dead-child-never-publishes-socket ()
  "Immediate and during-open child exits leave no shared client or timer."
  (let ((hermes-dashboard-transport--clients (make-hash-table :test #'equal))
        live process-plist closed scheduled replacement (opens 0) (spawns 0))
    (cl-letf (((symbol-function 'delete-process) #'ignore)
              ((symbol-function 'websocket-close) (lambda (ws) (setq closed ws))))
      (let ((hermes-dashboard-transport-process-live-p-function (lambda (_) live))
            (hermes-dashboard-transport-ready-timeout 5)
            (hermes-dashboard-transport-make-process-function
             (lambda (&rest plist)
               (setq process-plist plist live (> (cl-incf spawns) 1))
               (intern (format "child-%d" spawns))))
            (hermes-dashboard-transport-websocket-open-function
             (lambda (&rest _)
               (cl-incf opens)
               (when (= spawns 2)
                 (setq live nil)
                 (funcall (plist-get process-plist :sentinel) 'child-2 "exited\n"))
               (if (= spawns 2) 'foreign-websocket 'replacement-websocket)))
            (hermes-dashboard-transport-schedule-function
             (lambda (&rest args) (push args scheduled))))
        (dotimes (_ 2)
          (should-error
           (hermes-dashboard-transport-acquire
            :host "127.0.0.1" :port 4567 :start-mode 'spawn)))
        (should (and (= opens 1) (eq closed 'foreign-websocket)))
        (should-not scheduled)
        (should-not (gethash '(spawn "127.0.0.1" 4567)
                             hermes-dashboard-transport--clients))
        (setq replacement
              (hermes-dashboard-transport-acquire
               :host "127.0.0.1" :port 4567 :start-mode 'spawn))
        (should (eq (hermes-dashboard-transport-client-websocket replacement)
                    'replacement-websocket))))))

(ert-deftest hermes-transport-dashboard-reconnect-validates-child-around-open ()
  "Reconnect never opens for a dead child or retries after child exit in open."
  (let* ((hermes-dashboard-transport--clients (make-hash-table :test #'equal))
         (hermes-dashboard-transport-ready-timeout nil)
         (hermes-dashboard-transport-reconnect-max-attempts 3)
         (live nil) scheduled (opens 0)
         (key '(spawn "127.0.0.1" 4567))
         (client (make-hermes-dashboard-transport-client
                  :host "127.0.0.1" :port 4567 :token "token"
                  :credential-kind 'spawn :endpoint-key key :refcount 1
                  :reconnecting-p t :process 'child
                  :ready-promise (hermes--promise-make) :callback #'ignore)))
    (puthash key client hermes-dashboard-transport--clients)
    (let ((hermes-dashboard-transport-process-live-p-function (lambda (_) live))
          (hermes-dashboard-transport-websocket-open-function
           (lambda (&rest _) (cl-incf opens) 'foreign-websocket))
          (hermes-dashboard-transport-schedule-function
           (lambda (&rest args) (push args scheduled))))
      (hermes-dashboard-transport--reconnect-attempt client 0)
      (should (and (= opens 0) (not scheduled)))
      (should (hermes-dashboard-transport-client-stopping-p client))
      (setq live t scheduled nil)
      (let* ((second (make-hermes-dashboard-transport-client
                      :host "127.0.0.1" :port 4568 :token "token"
                      :credential-kind 'spawn :refcount 1 :reconnecting-p t
                      :process 'second-child
                      :ready-promise (hermes--promise-make) :callback #'ignore))
             (hermes-dashboard-transport-websocket-open-function
              (lambda (&rest _)
                (cl-incf opens)
                (setq live nil)
                (hermes-dashboard-transport--handle-process-exit
                 second 'second-child
                 (hermes-dashboard-transport-client-process-generation second))
                (error "child exited during open"))))
        (hermes-dashboard-transport--reconnect-attempt second 0)
        (should (and (= opens 1) (not scheduled)))
        (should (hermes-dashboard-transport-client-stopping-p second))))))

(ert-deftest hermes-transport-dashboard-reconnect-discards-stale-process-open ()
  "A process replacement closes the stale socket without harming remote attach."
  (let* ((live t) closed
         (hermes-dashboard-transport-process-live-p-function (lambda (_) live))
         (hermes-dashboard-transport-ready-timeout nil)
         (hermes-dashboard-transport-reconnect-max-attempts 3)
         (spawn (make-hermes-dashboard-transport-client
                 :host "127.0.0.1" :port 4567 :token "token"
                 :credential-kind 'spawn :refcount 1 :reconnecting-p t
                 :process 'old-child :callback #'ignore))
         (remote (make-hermes-dashboard-transport-client
                  :host "dash.example" :port 443 :credential-kind 'token
                  :refcount 1 :reconnecting-p t :callback #'ignore)))
    (cl-letf (((symbol-function 'websocket-close) (lambda (ws) (setq closed ws))))
      (let ((hermes-dashboard-transport-websocket-open-function
             (lambda (_url client)
               (if (eq client spawn)
                   (progn
                     (setf (hermes-dashboard-transport-client-process spawn)
                           'new-child)
                     (cl-incf
                      (hermes-dashboard-transport-client-process-generation spawn))
                     'stale-websocket)
                 'remote-websocket))))
        (hermes-dashboard-transport--reconnect-attempt spawn 0)
        (hermes-dashboard-transport--reconnect-attempt remote 0))
      (should (eq closed 'stale-websocket))
      (should-not (hermes-dashboard-transport-client-websocket spawn))
      (should (eq (hermes-dashboard-transport-client-process spawn) 'new-child))
      (should (eq (hermes-dashboard-transport-client-websocket remote)
                  'remote-websocket)))))

(ert-deftest hermes-transport-dashboard-emacs-exit-stops-only-spawn-owners ()
  "Repeated package shutdown stops registered children but leaves remote attach."
  (let* ((hermes-dashboard-transport--clients (make-hash-table :test #'equal))
         (first (make-hermes-dashboard-transport-client
                 :endpoint-key 'first :process 'child-1 :callback #'ignore))
         (second (make-hermes-dashboard-transport-client
                  :endpoint-key 'second :process 'child-2 :callback #'ignore))
         (remote (make-hermes-dashboard-transport-client
                  :endpoint-key 'remote :websocket 'remote-socket
                  :callback #'ignore))
         deleted)
    (puthash 'first first hermes-dashboard-transport--clients)
    (puthash 'second second hermes-dashboard-transport--clients)
    (puthash 'remote remote hermes-dashboard-transport--clients)
    (cl-letf (((symbol-function 'delete-process)
               (lambda (process) (push process deleted))))
      (hermes-dashboard-transport--stop-spawn-clients-on-exit)
      (hermes-dashboard-transport--stop-spawn-clients-on-exit))
    (should (equal (sort deleted
                         (lambda (left right)
                           (string< (symbol-name left) (symbol-name right))))
                   '(child-1 child-2)))
    (should (and (hermes-dashboard-transport-client-stopping-p first)
                 (hermes-dashboard-transport-client-stopping-p second)))
    (should-not (hermes-dashboard-transport-client-stopping-p remote))
    (should (eq (hermes-dashboard-transport-client-websocket remote)
                'remote-socket))
    (should (memq #'hermes-dashboard-transport--stop-spawn-clients-on-exit
                  kill-emacs-hook))))

(ert-deftest hermes-transport-true-flags-are-explicit ()
  "Only JSON true and the database integer flag are accepted."
  (dolist (value '(t 1)) (should (hermes-transport--true-p value)))
  (dolist (value '(nil :false :null 0 2 -1 1.0 "true" "1" (t) [t]))
    (should-not (hermes-transport--true-p value))))

(ert-deftest hermes-transport-server-request-negotiation-per-connection ()
  "Advertise once on readiness, preserve RPCs and explicitly accept old gateways."
  (let* ((client (hermes-test--dashboard-client))
         (hermes-dashboard-transport-request-timeout nil)
         (ready '((method . "event") (params . ((type . "gateway.ready")))))
         frames events
         (hermes-dashboard-transport-websocket-send-function
          (lambda (_socket text) (push (hermes-dashboard-transport--decode-frame text) frames))))
    (setf (hermes-dashboard-transport-client-callback client) (lambda (event) (push event events)))
    (dotimes (_ 2) (hermes-dashboard-transport--handle-frame client ready))
    (should (= (length frames) 1))
    (should (equal (hermes-transport--get (car frames) 'method) "client.capabilities"))
    (should (eq (hermes-transport--get (hermes-transport--get (car frames) 'params) 'server_requests) t))
    (hermes-dashboard-transport--handle-frame
     client `((id . ,(hermes-transport--get (car frames) 'id))
              (error . ((code . -32601) (message . "No such method")))))
    (should (eq (hermes-dashboard-transport-client-server-requests-capability client) 'unavailable))
    (should (seq-some (lambda (event) (string-match-p "legacy events only" (or (plist-get event :content) ""))) events))
    (let* (resolved
           (id (hermes-dashboard-transport-request client "ordinary" nil (lambda (value) (setq resolved value)))))
      (hermes-dashboard-transport--handle-frame client `((id . ,id) (result . ((ok . t)))))
      (should (equal resolved '((ok . t)))))
    (hermes-dashboard-transport--take-reconnect client "fixture reconnect" nil)
    (setf (hermes-dashboard-transport-client-websocket client) 'next
          (hermes-dashboard-transport-client-reconnecting-p client) nil)
    (hermes-dashboard-transport--handle-frame client ready)
    (should (= (length (seq-filter (lambda (frame) (equal (hermes-transport--get frame 'method) "client.capabilities")) frames)) 2))
    (hermes-dashboard-transport-stop client)))

(ert-deftest hermes-transport-rpc-failure-keeps-safe-string-discriminator ()
  "Numeric routing evidence survives without changing rejection string consumers."
  (let* ((client (hermes-test--dashboard-client))
         (hermes-dashboard-transport-request-timeout nil)
         (hermes-dashboard-transport-websocket-send-function #'ignore)
         reason
         (id (hermes-dashboard-transport-request client "slash.exec" nil nil
                                                  (lambda (text) (setq reason text)))))
    (setf (hermes-dashboard-transport-client-token client) "private-token")
    (hermes-dashboard-transport--handle-frame
     client `((id . ,id) (error . ((code . 4018) (message . "failed private-token")))))
    (should (stringp reason))
    (should-not (string-match-p "private-token" reason))
    (should (eql (get-text-property 0 'hermes-rpc-code reason) 4018))
    (should (equal (get-text-property 0 'hermes-rpc-method reason) "slash.exec"))))

(ert-deftest hermes-transport-rpc-failure-empty-message-keeps-code ()
  "An empty JSON-RPC error message still carries its code to string consumers."
  (dolist (message '("" nil))
    (let* ((client (hermes-test--dashboard-client))
           (hermes-dashboard-transport-request-timeout nil)
           (hermes-dashboard-transport-websocket-send-function #'ignore)
           reason
           (id (hermes-dashboard-transport-request client "process.list" nil nil
                                                    (lambda (text) (setq reason text)))))
      (hermes-dashboard-transport--handle-frame
       client (if message
                  (format "{\"jsonrpc\":\"2.0\",\"id\":%S,\"error\":{\"code\":-32601,\"message\":\"\"}}" id)
                (format "{\"jsonrpc\":\"2.0\",\"id\":%S,\"error\":{\"code\":-32601}}" id)))
      (should (stringp reason))
      (should (> (length reason) 0))
      (should (eql (get-text-property 0 'hermes-rpc-code reason) -32601))
      (should (equal (get-text-property 0 'hermes-rpc-method reason) "process.list")))))

(ert-deftest hermes-transport-rpc-failure-empty-message-redacts-code ()
  "An empty-message fallback never echoes a non-integer or secret code."
  (dolist (code '("\"private-token\"" "{\"x\":\"private-token\"}" "1.5"))
    (let* ((client (hermes-test--dashboard-client))
           (hermes-dashboard-transport-request-timeout nil)
           (hermes-dashboard-transport-websocket-send-function #'ignore)
           reason
           (id (hermes-dashboard-transport-request client "process.list" nil nil
                                                    (lambda (text) (setq reason text)))))
      (setf (hermes-dashboard-transport-client-token client) "private-token")
      (hermes-dashboard-transport--handle-frame
       client (format "{\"jsonrpc\":\"2.0\",\"id\":%S,\"error\":{\"code\":%s,\"message\":\"\"}}"
                      id code))
      (should (equal reason "Hermes dashboard request failed"))
      (should (equal (get-text-property 0 'hermes-rpc-method reason) "process.list"))))
  ;; An integer code equal to the secret text is still redacted.
  (let* ((client (hermes-test--dashboard-client))
         (hermes-dashboard-transport-request-timeout nil)
         (hermes-dashboard-transport-websocket-send-function #'ignore)
         reason
         (id (hermes-dashboard-transport-request client "process.list" nil nil
                                                  (lambda (text) (setq reason text)))))
    (setf (hermes-dashboard-transport-client-token client) "4242")
    (hermes-dashboard-transport--handle-frame
     client (format "{\"jsonrpc\":\"2.0\",\"id\":%S,\"error\":{\"code\":4242,\"message\":\"\"}}" id))
    (should (stringp reason))
    (should-not (string-match-p "4242" reason))
    (should (equal (get-text-property 0 'hermes-rpc-method reason) "process.list"))))

(ert-deftest hermes-transport-server-request-replay-rebind-and-cancel ()
  "Replay grants an unanswered request only to its current session subscriber."
  (let* ((client (hermes-test--dashboard-client))
         (hermes-dashboard-transport-request-timeout nil)
         (hermes-dashboard-transport-websocket-send-function #'ignore)
         events
         (first (hermes-dashboard-transport-subscribe client (lambda (event) (push event events))))
         (frame '((id . "replay") (method . "clarify")
                  (params . ((session_id . "owned") (question . "Q"))))))
    (hermes-dashboard-transport-subscribe-session client first "owned")
    (hermes-dashboard-transport--handle-frame client frame)
    (let ((old (plist-get (car events) :server-request)))
      (hermes-dashboard-transport-unsubscribe client first)
      (let ((next (hermes-dashboard-transport-subscribe client (lambda (event) (push event events)))))
        (hermes-dashboard-transport-subscribe-session client next "owned")
        (dolist (method '("session.resume" "session.activate" "session.events.since"))
          (let ((id (hermes-dashboard-transport-request client method nil #'ignore)))
            (hermes-dashboard-transport--handle-frame
             client `((id . ,id) (result . ((open_requests . [,frame])))))))
        ;; Duplicate replays retain the fresh handle without duplicate prompts.
        (should (= (length events) 2))
        (should-not (hermes-dashboard-transport-server-request-current-p old))
        (let ((current (plist-get (car events) :server-request)))
          (should (hermes-dashboard-transport-server-request-current-p current))
          (dolist (fields '(("foreign" "clarify" "replay")
                            ("owned" "approval" "replay")
                            ("owned" "clarify" "other")
                            ("owned" "clarify" "replay")))
            (hermes-dashboard-transport--handle-frame
             client `((method . "event")
                      (params . ((type . "request.cancel") (session_id . ,(nth 0 fields))
                                 (payload . ((method . ,(nth 1 fields)) (id . ,(nth 2 fields)))))))))
          (should-not (hermes-dashboard-transport-server-request-current-p current))
          (should (= (length events) 3))
          (hermes-dashboard-transport--handle-frame client frame)
          (should (= (length events) 3)))))))

;;;; Warm restart: the spawned dashboard is a declared, restartable process

(defun hermes-test--wr-sleeper (&rest args)
  "Start a disposable child process; ARGS are extra argv entries it carries."
  (make-process :name "hermes-wr-fake-dashboard"
                :command (append (list "python3" "-c" "import time; time.sleep(600)")
                                 args)
                :noquery t))

(defmacro hermes-test--with-wr-dashboard (spec &rest body)
  "Run BODY with SPEC = (CLIENT PROCESS ANSWERS) bound to a ready spawn client.
ANSWERS is an alist (METHOD . RESULT-or-(:reject REASON)) used to answer
`hermes-dashboard-transport-request'."
  (declare (indent 1))
  (let ((client (nth 0 spec)) (process (nth 1 spec)) (answers (nth 2 spec)))
    `(let* ((hermes-dashboard-transport--clients (make-hash-table :test #'equal))
            (,process (hermes-test--wr-sleeper "dashboard" "--port" "19555"))
            (,client (make-hermes-dashboard-transport-client
                      :host "127.0.0.1" :port 19555 :process ,process
                      :ready-p t :refcount 1 :callback #'ignore
                      :endpoint-key (list 'spawn "127.0.0.1" 19555))))
       (puthash (list 'spawn "127.0.0.1" 19555) ,client hermes-dashboard-transport--clients)
       (unwind-protect
           (cl-letf (((symbol-function 'hermes-dashboard-transport-request)
                      (lambda (_client method &optional _params resolve reject)
                        (let ((answer (cdr (assoc method ,answers))))
                          (run-at-time 0.01 nil
                                       (lambda ()
                                         (if (eq (car-safe answer) :reject)
                                             (funcall reject (cadr answer))
                                           (funcall resolve answer)))))
                        1)))
             ,@body)
         (when (process-live-p ,process) (delete-process ,process))))))

(defun hermes-test--wr-idle-answers (&rest overrides)
  "Return dashboard answers for an idle dashboard, with OVERRIDES first."
  (append overrides
          '(("session.active_list"
             . ((sessions . (((id . "live-1") (status . "idle") (title . "Chat")
                              (session_key . "stored-1"))))))
            ("delegation.status" . ((active . nil)))
            ("agents.list" . ((processes . nil))))))

(ert-deftest hermes-transport-dashboard-process-declares-warm-restart ()
  "The spawned dashboard process carries a warm-restart declaration."
  (let* ((client (make-hermes-dashboard-transport-client :callback #'ignore))
         (process nil)
         (hermes-dashboard-transport-make-process-function
          (lambda (&rest _) (setq process (hermes-test--wr-sleeper)))))
    (unwind-protect
        (progn
          (hermes-dashboard-transport--start-process client '("hermes") nil)
          (should (eq (process-get process 'warm-restart)
                      #'hermes-dashboard-transport--warm-restart-entry)))
      (when (process-live-p process) (delete-process process)))))

(ert-deftest hermes-transport-dashboard-warm-restart-idle-restarts ()
  "An idle dashboard whose sessions all belong to Emacs chats restarts."
  (hermes-test--with-wr-dashboard (client process (hermes-test--wr-idle-answers))
    (puthash "live-1" 'chat-token (hermes-dashboard-transport-client-session-index client))
    (let ((entry (hermes-dashboard-transport--warm-restart-entry process)))
      (should (eq (plist-get entry :strategy) 'handler))
      (should (string-match-p "Hermes dashboard" (plist-get entry :reason)))
      (should (string-match-p "19555" (plist-get entry :reason)))
      (should (eq (plist-get entry :restore) #'hermes-dashboard-transport-warm-restart-restore))
      (should (equal (plist-get (plist-get entry :data) :port) 19555))
      (should (equal (plist-get (plist-get entry :data) :host) "127.0.0.1"))
      (should (eql (plist-get (plist-get entry :data) :pid) (process-id process))))))

(ert-deftest hermes-transport-dashboard-warm-restart-blocks-running-work ()
  "Turns, subagents, background processes and foreign clients BLOCK."
  (dolist (case
           `((("session.active_list"
               . ((sessions . (((id . "live-1") (status . "working") (title . "Busy")))))))
             (("delegation.status"
               . ((active . (((subagent_id . "sa-1") (goal . "lane")))))))
             (("agents.list"
               . ((processes . (((session_id . "proc_1") (command . "cargo build")
                                 (status . "running")))))))
             (("session.active_list"
               . ((sessions . (((id . "tui-1") (status . "idle") (title . "TUI")))))))
             (("delegation.status" . (:reject "boom")))))
    (hermes-test--with-wr-dashboard (client process (apply #'hermes-test--wr-idle-answers case))
      (puthash "live-1" 'chat-token (hermes-dashboard-transport-client-session-index client))
      (let ((entry (hermes-dashboard-transport--warm-restart-entry process)))
        (should (eq (plist-get entry :strategy) 'blocked))
        (should (string-match-p "Hermes dashboard" (plist-get entry :reason)))))))

(ert-deftest hermes-transport-dashboard-warm-restart-unknown-state-blocks ()
  "A dashboard that is not connected or does not answer is BLOCKED."
  (let ((hermes-dashboard-transport-warm-restart-timeout 0.3))
    (hermes-test--with-wr-dashboard (client process nil)
      (setf (hermes-dashboard-transport-client-ready-p client) nil)
      (should (eq (plist-get (hermes-dashboard-transport--warm-restart-entry process)
                             :strategy)
                  'blocked)))
    (hermes-test--with-wr-dashboard (client process nil)
      (cl-letf (((symbol-function 'hermes-dashboard-transport-request)
                 (lambda (&rest _) 1)))
        (should (eq (plist-get (hermes-dashboard-transport--warm-restart-entry process)
                               :strategy)
                    'blocked))))
    (let ((hermes-dashboard-transport--clients (make-hash-table :test #'equal))
          (stray (hermes-test--wr-sleeper)))
      (unwind-protect
          (should (eq (plist-get (hermes-dashboard-transport--warm-restart-entry stray)
                                 :strategy)
                      'blocked))
        (delete-process stray)))))

(ert-deftest hermes-transport-dashboard-warm-restart-malformed-state-blocks ()
  "Successful missing, scalar, or malformed collections cannot certify idle."
  (dolist (spec '(("session.active_list" . sessions)
                  ("delegation.status" . active)
                  ("agents.list" . processes)))
    (dolist (result (list nil '((other . nil)) 42
                         (list (cons (cdr spec) ""))
                         (list (cons (cdr spec) :json-null))
                         (list (cons (cdr spec) '((status . "idle"))))
                         (list (cons (cdr spec) (list nil)))
                         (list (cons (cdr spec) (list '((other . "unknown")))))))
      (hermes-test--with-wr-dashboard
          (client process (hermes-test--wr-idle-answers (cons (car spec) result)))
        (puthash "live-1" 'chat-token (hermes-dashboard-transport-client-session-index client))
        (let ((entry (hermes-dashboard-transport--warm-restart-entry process)))
          (should (eq (plist-get entry :strategy) 'blocked)))))))

(ert-deftest hermes-transport-dashboard-warm-restart-wire-state-validation ()
  "Real request registration must distinguish empty arrays from null/false/objects."
  (let ((request (symbol-function 'hermes-dashboard-transport-request)))
    (dolist (spec '(("session.active_list" . "sessions")
                    ("delegation.status" . "active")
                    ("agents.list" . "processes")))
      (dolist (value '("[]" "null" "false" "{}" "\"\""))
        (hermes-test--with-wr-dashboard (client process nil)
          (cl-letf (((symbol-function 'hermes-dashboard-transport-request) request)
                    ((symbol-function 'hermes-dashboard-transport--send-frame)
                     (lambda (owner id method _frame _reject)
                       (let ((key (cdr (assoc method '(("session.active_list" . "sessions")
                                                      ("delegation.status" . "active")
                                                      ("agents.list" . "processes"))))))
                         (hermes-dashboard-transport--handle-frame
                          owner (format "{\"jsonrpc\":\"2.0\",\"id\":%s,\"result\":{\"%s\":%s}}"
                                        (json-encode id) key (if (equal method (car spec)) value "[]")))))))
            (let ((entry (hermes-dashboard-transport--warm-restart-entry process)))
              (ert-info ((format "%s collection %s: %S" (car spec) value entry))
                (should (eq (plist-get entry :strategy)
                            (if (equal value "[]") 'handler 'blocked)))))))))))

(ert-deftest hermes-transport-dashboard-warm-restart-explicit-empty-state ()
  "Explicit empty arrays are idle in both ordinary and lossless JSON forms."
  (dolist (parse '(hermes-transport-json-parse hermes-transport-json-parse-lossless))
    (hermes-test--with-wr-dashboard
        (client process
                (list (cons "session.active_list" (funcall parse "{\"sessions\":[]}"))
                      (cons "delegation.status" (funcall parse "{\"active\":[]}"))
                      (cons "agents.list" (funcall parse "{\"processes\":[]}"))))
      (should (eq (plist-get (hermes-dashboard-transport--warm-restart-entry process)
                             :strategy)
                  'handler)))))

(ert-deftest hermes-transport-dashboard-warm-restart-restore-respawns ()
  "The successor starts the same dashboard endpoint and keeps it up.
An orphaned predecessor dashboard still bound to the port is stopped
first; an unrelated process with that PID is left alone."
  (let ((orphan (hermes-test--wr-sleeper "dashboard" "--port" "19556"))
        (unrelated (hermes-test--wr-sleeper "something-else"))
        acquired)
    (unwind-protect
        (cl-letf (((symbol-function 'hermes-dashboard-transport-acquire)
                   (lambda (&rest args) (setq acquired args) 'client)))
          (hermes-dashboard-transport-warm-restart-restore
           (list :host "127.0.0.1" :port 19556 :command "/bin/hermes"
                 :pid (process-id orphan)))
          (should (equal (plist-get acquired :host) "127.0.0.1"))
          (should (equal (plist-get acquired :port) 19556))
          (should (equal (plist-get acquired :command) "/bin/hermes"))
          (should (eq (plist-get acquired :start-mode) 'spawn))
          (should-not (process-live-p orphan))
          (hermes-dashboard-transport-warm-restart-restore
           (list :host "127.0.0.1" :port 19557 :pid (process-id unrelated)))
          (should (process-live-p unrelated)))
      (dolist (p (list orphan unrelated))
        (when (process-live-p p) (delete-process p))))))

(ert-deftest hermes-transport-dashboard-drops-session-bookkeeping-events ()
  "Usage ticks and title pushes are not transcript events."
  (should-not (hermes-test--dashboard-events
               '("session.usage" . ((usage . ((model . "m") (calls . 1)))))
               '("session.title" . ((session_id . "stored") (title . "Title"))))))

(defconst hermes-test--released-control
  '((goal . ((title . "Ship the release") (status . "active")
             (turns_used . 3) (max_turns . 20)
             (contract . ((outcome . "A working release") (verification . "")
                          (constraints . "") (boundaries . "") (stop_when . "")))
             (subgoals . ["Test recovery" "Review changes"])
             (gates . [((command . "make check") (timeout_seconds . 600)
                        (max_retries . 2) (attempts . 1) (last_exit_code . :null))])
             (created_at . 100) (last_verdict . "continue")
             (wait_barrier . ((type . "pid") (target . 42) (reason . "Build")))))
    (loop . ((prompt . "Check progress") (status . "active") (mode . "interval")
             (interval_seconds . 300) (current_delay . 300) (times . 5)
             (until . "") (max_ticks . 100) (ticks_fired . 2)
             (created_at . 100) (last_fired_at . 150) (next_due_at . 450)
             (awaiting_response . :false) (deferred_by_goal . t)))
    (heartbeat . :null)
    (revision . "3f2a") (updated_at . 150))
  "A `session.control' snapshot exactly as the released backend shapes it.")

(ert-deftest hermes-transport-dashboard-normalizes-control-update ()
  "A pushed control snapshot becomes one structured, non-transcript event."
  (let* ((events (hermes-test--dashboard-events
                  `("session.control.update" . ((control . ,hermes-test--released-control)))))
         (event (car events))
         (control (plist-get event :control))
         (goal (plist-get control :goal))
         (loop (plist-get control :loop)))
    (should (= (length events) 1))
    (should (eq (plist-get event :type) 'session-control))
    (should (equal (plist-get event :session-id) "sid"))
    (should (equal (plist-get control :revision) "3f2a"))
    (should (= (plist-get control :updated-at) 150))
    (should (equal (plist-get goal :subgoals) '("Test recovery" "Review changes")))
    (should (equal (plist-get goal :contract) '(:outcome "A working release")))
    (should (equal (plist-get goal :gates)
                   '((:command "make check" :timeout-seconds 600
                      :max-retries 2 :attempts 1))))
    (should (equal (plist-get goal :wait-barrier)
                   '(:type "pid" :target "42" :reason "Build")))
    (should (eq (plist-get loop :deferred-by-goal) t))
    (should-not (plist-member loop :awaiting-response))
    (should-not (plist-member loop :until))
    (should (plist-member control :heartbeat))
    (should-not (plist-get control :heartbeat))
    (should-not (hermes-chat--transcript-event-p event))))

(ert-deftest hermes-transport-dashboard-control-update-rejects-malformed ()
  "A malformed control snapshot makes no claim; an empty one clears."
  (let ((empty '((goal . :null) (loop . :null) (heartbeat . :null)
                 (revision . "") (updated_at . 0))))
    (should (equal (plist-get (plist-get (car (hermes-test--dashboard-events
                                                `("session.control.update"
                                                  . ((control . ,empty)))))
                                         :control)
                              :revision)
                   ""))
    (dolist (bad (list '((revision . "x"))
                       '((goal . :null) (loop . :null) (heartbeat . :null)
                         (revision . 7))
                       (cons '(goal . ((status . "exploded"))) (cdr empty))
                       :null))
      (should-not (hermes-test--dashboard-events
                   `("session.control.update" . ((control . ,bad))))))))

(ert-deftest hermes-transport-work-last-line-skips-shell-logout ()
  "A login shell's closing `logout' does not hide the process's last line."
  (should (equal (hermes-transport-work-last-line
                  "step 1\nerror: probe failing on purpose\nlogout\n")
                 "error: probe failing on purpose"))
  (should (equal (hermes-transport-work-last-line "ok\n  logout  \n\n") "ok"))
  ;; Only a bare final line: other mentions stay.
  (should (equal (hermes-transport-work-last-line "logout\ndone") "done"))
  (should (equal (hermes-transport-work-last-line "x\nlogout now") "logout now"))
  (should-not (hermes-transport-work-last-line "logout")))

(ert-deftest hermes-transport-dashboard-drops-agent-terminal-events ()
  "Desktop terminal-tab events never become bare transcript labels."
  (should-not (hermes-test--dashboard-events
               '("agent.terminal.output" . ((process_id . "proc_1") (chunk . "logout\n")))
               '("terminal.close" . ((process_id . "proc_1"))))))

(ert-deftest hermes-transport-work-subagents-reads-persisted-failures ()
  "Failed delegation tasks become read-only rows keyed by delegation and task."
  (let ((parse #'hermes-transport-json-parse-lossless))
    (should (equal (hermes-transport-work-subagents
                    (funcall parse "{\"subagents\":[]}"))
                   nil))
    (let ((rows (hermes-transport-work-subagents
                 (funcall parse "{\"subagents\":[],\"delegations\":[{\"delegation_id\":\"d1\",\"task_index\":2,\"status\":\"timeout\",\"goal\":\"Audit\",\"error\":\"Timed out\",\"dispatched_at\":10,\"completed_at\":70}]}"))))
      (should (equal (car rows)
                     '(:key (delegate . "delegation:d1:2") :id "delegation:d1:2"
                            :kind delegate :persisted t :state failed
                            :delegation-id "d1" :task-index 2 :status "timeout"
                            :goal "Audit" :error "Timed out" :started 10 :finished 70))))
    (should-error (hermes-transport-work-subagents
                   (funcall parse "{\"subagents\":[],\"delegations\":[{\"delegation_id\":\"d1\",\"task_index\":\"x\"}]}")))))

(defconst hermes-transport-test--connection-target
  '((name . "github") (kind . "connector") (action . "reconnect")
    (state . "initiated") (resolved . :false) (alias . "work")
    (instructions . "Approve access in the browser tab.")
    (connect_url . "https://connect.example/authorize?state=abc")
    (connection_id . "ca_123") (attempt . "a1"))
  "A connector target as `Target.snapshot' sends it.")

(ert-deftest hermes-transport-dashboard-connection-request-is-structured ()
  "A `connection.request' frame is a typed operation, not transcript text."
  (let* ((events (hermes-test--dashboard-events
                  `("connection.request"
                    . ((op_id . "op-1") (seq . 3) (deadline_at . 2000000000.5)
                       (timeout_seconds . 600) (tool_call_id . "call-1")
                       (targets . [,hermes-transport-test--connection-target])))))
         (event (car events))
         (operation (plist-get event :operation))
         (target (car (plist-get operation :targets))))
    (should (= 1 (length events)))
    (should (eq (plist-get event :type) 'connection))
    (should (equal (plist-get event :session-id) "sid"))
    (should (equal (plist-get operation :id) "op-1"))
    (should (= (plist-get operation :seq) 3))
    (should (equal (plist-get operation :tool-call-id) "call-1"))
    (should-not (plist-get operation :settled))
    (should (equal (plist-get target :connect-url)
                   "https://connect.example/authorize?state=abc"))
    (should (equal (plist-get target :alias) "work"))
    (should (equal (plist-get target :state) "initiated"))))

(ert-deftest hermes-transport-dashboard-connection-update-needs-own-session ()
  "Updates count only when their owner is the session the frame names."
  (let ((update (lambda (owner)
                  (hermes-test--dashboard-events
                   `("connection.update"
                     . ((op_id . "op-1") (seq . 4) (deadline_at . 2000000000)
                        (settled . t) (settled_at . 2000000001)
                        (settled_by . "all_resolved") (owner . ,owner)
                        (target . "github") (from . "initiated")
                        (to . "connected") (actor . "backend_watcher")
                        (targets . [((name . "github") (kind . "connector")
                                     (action . "reconnect")
                                     (state . "connected"))])))))))
    (let ((operation (plist-get (car (funcall update '((type . "session")
                                                       (session_id . "sid"))))
                                :operation)))
      (should (plist-get operation :settled))
      (should (equal (plist-get (car (plist-get operation :targets)) :state)
                     "connected")))
    (should-not (funcall update '((type . "session") (session_id . "other"))))
    (should-not (funcall update '((type . "account"))))))

(ert-deftest hermes-transport-dashboard-connection-drops-secrets-and-bad-frames ()
  "Credential values never leave normalization; malformed frames vanish."
  (let* ((target (append '((required_env
                            . [((name . "API_KEY") (required . t) (secret . t)
                                (default . "must-not-retain")
                                (prompt . "Linear API key"))])
                           (token . "must-not-retain"))
                         (assq-delete-all
                          'connect_url
                          (copy-tree hermes-transport-test--connection-target))
                         '((connect_url . "javascript:alert(1)"))))
         (events (hermes-test--dashboard-events
                  `("connection.request"
                    . ((op_id . "op-1") (seq . 1) (deadline_at . 1)
                       (timeout_seconds . 1) (targets . [,target])))
                  '("connection.request"
                    . ((op_id . "bad") (seq . -1) (targets . [])))
                  '("connection.request"
                    . ((op_id . "dup") (seq . 1)
                       (targets . [((name . "a") (kind . "mcp") (state . "pending"))
                                   ((name . "a") (kind . "mcp") (state . "pending"))])))))
         (only (car (plist-get (plist-get (car events) :operation) :targets))))
    (should (= 1 (length events)))
    (should-not (string-match-p "must-not-retain" (prin1-to-string events)))
    (should (equal (plist-get only :needs) '("Linear API key")))
    (should-not (plist-get only :connect-url))))

(ert-deftest hermes-transport-dashboard-connection-directory-operation ()
  "A display operation has no targets but still opens a card."
  (let ((operation (plist-get
                    (car (hermes-test--dashboard-events
                          '("connection.request"
                            . ((op_id . "op-d") (seq . 1) (deadline_at . 1)
                               (timeout_seconds . 1) (targets . [])
                               (display . ((suggested . ["gmail" "github"])))))))
                    :operation)))
    (should (equal (plist-get operation :suggested) '("gmail" "github")))
    (should-not (plist-get operation :targets))))

(ert-deftest hermes-transport-dashboard-connection-directory-settlement ()
  "A directory settlement update has no targets and no display, yet counts."
  (let* ((events (hermes-test--dashboard-events
                  '("connection.update"
                    . ((op_id . "op-d") (seq . 1) (deadline_at . 1)
                       (settled . t) (settled_at . 2) (settled_by . "deadline")
                       (owner . ((type . "session") (session_id . "sid")))
                       (targets . [])))
                  '("connection.update"
                    . ((op_id . "op-x") (seq . 1) (settled . t)
                       (owner . ((type . "session") (session_id . "sid")))))))
         (operation (plist-get (car events) :operation)))
    (should (= 1 (length events)))
    (should (equal (plist-get operation :id) "op-d"))
    (should (plist-get operation :settled))
    (should (equal (plist-get operation :settled-by) "deadline"))
    (should-not (plist-get operation :targets))))

(ert-deftest hermes-transport-dashboard-connection-needs-only-required ()
  "Only fields the backend requires are needs; omitted `required' means yes."
  (let* ((field (lambda (name &rest extra)
                  (append extra `((name . ,name) (secret . t) (default . "")))))
         (target `((name . "linear") (kind . "mcp") (state . "pending")
                   (required_env
                    . [,(funcall field "OPTIONAL_A" '(required . :false))
                       ,(funcall field "OPTIONAL_B" '(required . :null))
                       ,(funcall field "TOKEN")
                       ,(funcall field "KEY" '(required . t))])))
         (events (hermes-test--dashboard-events
                  `("connection.request"
                    . ((op_id . "op-1") (seq . 0) (targets . [,target]))))))
    (should (equal (plist-get (car (plist-get (plist-get (car events) :operation)
                                              :targets))
                              :needs)
                   '("TOKEN" "KEY")))))

(provide 'hermes-transport-tests)
;;; hermes-transport-tests.el ends here
