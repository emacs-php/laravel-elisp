;;; advanced-test.el --- Tests for parity features with Laravel Go/Rust -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'test-helper)

;;; 1. Signed URLs & Extra Query Params

(laravel-deftest test-signed-urls-expiration-and-middleware ()
  (laravel-routes :web
    (GET "/Exports/{id}"
         (lambda (req)
           (laravel-response-json (list :id (laravel-request-param 'id req)
                                        :fmt (laravel-request-query-param "fmt" "csv" req))))
         :name 'exports.download
         :middleware '(laravel-signed-middleware)))
  ;; Unused params become query string parameters
  (should (equal (laravel-route-url 'exports.download '(:id 42 :fmt "pdf"))
                 "/Exports/42?fmt=pdf"))
  ;; Unsigned URL is rejected with 403
  (laravel-assert-forbidden (laravel-test-get "/Exports/42?fmt=pdf"))
  ;; Valid signed URL succeeds
  (let ((signed (laravel-signed-route-url 'exports.download '(:id 42 :fmt "pdf"))))
    (thread-first (laravel-test-get signed)
                  (laravel-assert-ok)
                  (laravel-assert-json '(:id "42" :fmt "pdf")))
    ;; Tampering query string invalidates signature
    (laravel-assert-forbidden
     (laravel-test-get (replace-regexp-in-string "fmt=pdf" "fmt=xlsx" signed))))
  ;; Temporary signed URL honors `laravel-travel'
  (let ((temp-url (laravel-temporary-signed-route-url
                   'exports.download (laravel-minutes 10) '(:id 99))))
    (laravel-travel (laravel-minutes 5)
      (laravel-assert-ok (laravel-test-get temp-url)))
    (laravel-travel (laravel-minutes 11)
      (laravel-assert-forbidden (laravel-test-get temp-url)))))

;;; 2. Sanctum Personal Access Tokens (Bearer Auth)

(laravel-defhandler test--api-token-profile (req)
  (:auth t)
  (laravel-response-json
   (list :email (plist-get (laravel-auth-user req) :email)
         :can_write (if (laravel-token-can-p "posts:write" req) t :json-false)
         :can_read (if (laravel-token-can-p "posts:read" req) t :json-false))))

(laravel-deftest test-sanctum-bearer-tokens-abilities-and-revocation ()
  (laravel-personal-access-tokens-create-table)
  (laravel-routes :api
    (GET "/me" #'test--api-token-profile)
    (DELETE "/me/token"
            (lambda (req)
              (laravel-auth-check req)
              (laravel-revoke-current-token req)
              (laravel-make-response :status 204 :body ""))
            :middleware '(laravel-auth-sanctum-middleware)))
  (let* ((alice (laravel-factory 'user :state '(:email "alice-tok@example.com")))
         (issued (laravel-create-token alice "cli" '("posts:read") (laravel-hours 1)))
         (plain (plist-get issued :plain_text_token))
         (auth-hdr `(("Authorization" . ,(concat "Bearer " plain))
                     ("Accept" . "application/json"))))
    ;; Unauthenticated request returns 401
    (laravel-assert-unauthorized (laravel-test-get-json "/api/me"))
    ;; Bearer token authenticates and enforces scoped abilities
    (let ((res (laravel-test-get "/api/me" nil auth-hdr)))
      (laravel-assert-ok res)
      (laravel-assert-json res '(:email "alice-tok@example.com"
                                 :can_read t
                                 :can_write :json-false)))
    ;; Expired token returns 401
    (laravel-travel (laravel-hours 2)
      (laravel-assert-unauthorized (laravel-test-get "/api/me" nil auth-hdr)))
    ;; Revoking token invalidates subsequent calls
    (laravel-assert-no-content (laravel-test-delete "/api/me/token" nil nil auth-hdr))
    (laravel-assert-unauthorized (laravel-test-get "/api/me" nil auth-hdr))))

;;; 3. Remember Me, Password Reset & Signed Email Verification

(laravel-deftest test-remember-me-password-reset-and-email-verification ()
  (laravel-password-reset-tokens-create-table)
  (laravel-routes :web
    (POST "/test-remember-login"
          (lambda (req)
            (let ((u (laravel-model-find 'user 1)))
              (laravel-auth-login u req t)
              (laravel-response-json '(:logged_in t)))))
    (GET "/email/verify/{id}/{hash}"
         (lambda (req)
           (laravel-verify-email-request req)
           (laravel-response-json '(:verified t)))
         :name 'verification.verify)
    (GET "/verified-only"
         (lambda (_req) (laravel-response-json '(:secret "vip")))
         :middleware '(laravel-verified-middleware)))
  (let ((bob (user-create (list :name "Bob"
                                :email "bob@example.com"
                                :password (laravel-hash-make "old-pass" 4)
                                :email_verified_at nil))))
    ;; Password reset lifecycle + TTL check
    (let ((tok (laravel-password-create-token "bob@example.com")))
      (laravel-travel (laravel-hours 2)
        (should-not (laravel-password-reset "bob@example.com" tok "new-pass")))
      (should (laravel-password-reset "bob@example.com" tok "new-pass"))
      (should (laravel-hash-check "new-pass" (plist-get (user-find (plist-get bob :id)) :password)))
      ;; Token is single-use
      (should-not (laravel-password-reset "bob@example.com" tok "other-pass")))

    ;; Remember-Me cookie restores user even when session store is cleared
    (let* ((login-res (laravel-test-get "/"))
           (_ (string-match "name=\"_token\" value=\"\\([^\"]+\\)\""
                            (laravel-response-body login-res)))
           (csrf (match-string 1 (laravel-response-body login-res))))
      (laravel-test-post "/test-remember-login"
                         (format "_token=%s" csrf)
                         nil
                         '(("Content-Type" . "application/x-www-form-urlencoded")))
      ;; Wipe server session store completely; remember_web cookie still authenticates!
      (clrhash (laravel-app-session-store (laravel-app)))
      ;; Unverified user gets 403 (NOT 401!) on verified-only route, proving remember-me worked
      (laravel-assert-forbidden (laravel-test-get-json "/verified-only"))
      ;; Signed email verification link marks user verified
      (let ((vurl (laravel-email-verification-url bob 600 'verification.verify)))
        (laravel-assert-ok (laravel-test-get vurl))
        (should (laravel-user-verified-p (user-find (plist-get bob :id))))
        (thread-first (laravel-test-get-json "/verified-only")
                      (laravel-assert-ok)
                      (laravel-assert-json '(:secret "vip")))))))

;;; 4. Outgoing HTTP Client (`Http::fake', sequences, retries, stray guard & live TCP)

(laravel-deftest test-http-client-fakes-sequences-retries-and-stray-blocking ()
  (laravel-prevent-stray-requests t)
  (laravel-fake-http
   `(("https://api.github.com/users/*"
      . ,(laravel-fake-http-response '(:login "zonuexe" :role "maintainer") 200))
     ("https://flaky.example.com/ping"
      . ,(laravel-fake-http-sequence
          (list (laravel-fake-http-response '(:error "busy") 503)
                (laravel-fake-http-response '(:pong t) 200))))))
  ;; JSON GET with query params + Bearer token
  (let ((res (laravel-http-get "https://api.github.com/users/zonuexe"
                               :bearer "ghp_secret"
                               :query '(:tab "repos"))))
    (should (laravel-client-response-ok-p res))
    (should (equal (plist-get (laravel-client-response-json res) :login) "zonuexe")))
  ;; Automatic retry recovers from initial 503 response in sequence
  (let ((res2 (laravel-http-get "https://flaky.example.com/ping" :retries 1)))
    (should (laravel-client-response-ok-p res2))
    (should (eq (plist-get (laravel-client-response-json res2) :pong) t)))
  (laravel-assert-http-sent "https://api.github.com/users/zonuexe?tab=repos")
  (laravel-assert-http-sent
   (lambda (req)
     (equal (cdr (assoc "Authorization" (laravel-client-request-headers req)))
            "Bearer ghp_secret")))
  (laravel-assert-http-not-sent "https://evil.example.com/*")
  ;; Unstubbed stray request is blocked!
  (should-error (laravel-http-get "https://unmocked.example.com/data")
                :type 'laravel-http-client-error))

(ert-deftest test-http-client-live-loopback-request ()
  (let ((app (funcall laravel-test-app-factory)))
    (laravel-with-app app
      (laravel-boot app)
      (unwind-protect
          (let* ((srv (laravel-serve :host "127.0.0.1" :port 0 :app app :blocking nil))
                 (port (cadr (process-contact srv)))
                 (res (laravel-http-get (format "http://127.0.0.1:%d/api/version" port))))
            (should (laravel-client-response-ok-p res))
            (should (stringp (plist-get (laravel-client-response-json res) :laravel))))
        (laravel-stop-server)
        (laravel-db-close app)))))

;;; 5. Mailables (`resend' + `Mail::fake') & Multi-channel Notifications

(laravel-defmailable test--welcome-mailable (name)
  (list :subject (format "Welcome, %s!" name)
        :text (format "Hi %s, welcome aboard." name)
        :html (format "<h1>Welcome %s</h1>" name)))

(laravel-defnotification test--invoice-paid-notification (amount)
  :via '(mail database broadcast slack)
  :mail (test--welcome-mailable (plist-get notifiable :name))
  :database (list :amount amount :currency "JPY")
  :slack (list :text (format "Invoice paid: ¥%d" amount)
               :webhook-url "https://hooks.slack.com/services/T00/B00/XXX"))

(laravel-deftest test-mailables-resend-transport-and-notifications ()
  (laravel-notifications-create-table)
  (let ((alice (laravel-factory 'user :state '(:name "Alice" :email "alice@example.com"))))
    ;; 1. Mail::fake + Notification::fake assertions
    (laravel-fake-mail)
    (laravel-mail-send alice (test--welcome-mailable "Alice"))
    (laravel-assert-mail-sent
     'test--welcome-mailable
     (lambda (m) (member "alice@example.com" (plist-get m :to))))

    (laravel-fake-notifications)
    (laravel-notify alice (test--invoice-paid-notification 5000))
    (laravel-assert-notification-sent alice 'test--invoice-paid-notification)

    ;; 2. Real multi-channel delivery (Resend HTTP + Slack Webhook + DB + Broadcast)
    (remhash 'mail (laravel-app-fakes (laravel-app)))
    (remhash 'notifications (laravel-app-fakes (laravel-app)))
    (puthash "MAIL_MAILER" "resend" (laravel-app-env-vars (laravel-app)))
    (puthash "RESEND_API_KEY" "re_test_123" (laravel-app-env-vars (laravel-app)))
    (laravel-fake-http
     `(("https://api.resend.com/emails" . ,(laravel-fake-http-response '(:id "em_1") 200))
       ("https://hooks.slack.com/*" . ,(laravel-fake-http-response "ok" 200))))
    (laravel-fake-broadcasts)
    (laravel-notify alice (test--invoice-paid-notification 12000))

    ;; Resend API & Slack Webhook were both called via laravel-http-client
    (laravel-assert-http-sent "https://api.resend.com/emails")
    (laravel-assert-http-sent "https://hooks.slack.com/*")
    ;; Broadcast channel received notification
    (laravel-assert-broadcasted
     (format "users.%d.notifications" (plist-get alice :id))
     "test--invoice-paid-notification")
    ;; Database notification stored, hydrated, and marked read
    (let ((unread (laravel-unread-notifications alice)))
      (should (= (length unread) 1))
      (should (= (plist-get (plist-get (car unread) :data) :amount) 12000))
      (laravel-mark-notification-read (car unread))
      (should (null (laravel-unread-notifications alice))))))

;;; 6. Query Builder JOINs/Aggregates/Cursor, `belongs-to-many' Pivots & FTS5 Search

(laravel-defmodel role
  :table "roles")

(laravel-defmodel member
  :table "members"
  :relations '((belongs-to-many roles :model role :pivot member_role)))

(laravel-defmodel article
  :table "articles"
  :searchable '(title body))

(laravel-deftest test-joins-aggregates-cursor-pagination-pivots-and-fts5 ()
  (laravel-create-table roles (id) (string name :unique t) (timestamps))
  (laravel-create-table members (id) (string name) (timestamps))
  (laravel-create-table member_role
    (id)
    (foreign-id member_id)
    (foreign-id role_id))
  (laravel-create-table articles (id) (string title) (text body) (integer views :default 0) (timestamps))
  (laravel-schema-create-fts 'articles_fts '(title body))

  ;; Aggregates, Pluck, Chunk, and Cursor Pagination
  (article-create '(:title "Emacs Lisp Web" :body "Full-stack Emacs framework with SQLite" :views 100))
  (article-create '(:title "SQLite FTS5 Guide" :body "BM25 ranking inside Emacs Lisp" :views 250))
  (article-create '(:title "Cooking Pasta" :body "Boil water and add salt" :views 50))
  (should (= (laravel-sum (article-query) 'views) 400))
  (should (= (laravel-max (article-query) 'views) 250))
  (should (= (laravel-min (article-query) 'views) 50))
  (should (= (length (laravel-pluck (article-query) 'title)) 3))

  (let ((batches 0))
    (laravel-chunk (laravel-order-by (article-query) 'id 'asc) 2
                   (lambda (_b) (cl-incf batches)))
    (should (= batches 2)))

  (let* ((p1 (laravel-cursor-paginate (article-query) 2))
         (p2 (laravel-cursor-paginate (article-query) 2 (plist-get p1 :next_cursor))))
    (should (= (length (plist-get p1 :data)) 2))
    (should (eq (plist-get p1 :has_more) t))
    (should (= (length (plist-get p2 :data)) 1))
    (should-not (plist-get p2 :has_more)))

  ;; FTS5 Search (Scout-style automatic sync on create/update/delete)
  (let ((hits (article-search "Emacs")))
    (should (= (length hits) 2)))
  (let ((pasta (laravel-first (laravel-where (article-query) 'title "Cooking Pasta"))))
    (article-update pasta '(:body "Cooking with Emacs Org-mode timers"))
    (should (= (length (article-search "Emacs")) 3))
    (article-delete pasta)
    (should (= (length (article-search "Emacs")) 2)))

  ;; Many-to-Many (`belongs-to-many') attach / sync / eager load / with-count / JOIN
  (let ((admin (role-create '(:name "admin")))
        (editor (role-create '(:name "editor")))
        (viewer (role-create '(:name "viewer")))
        (m1 (member-create '(:name "Kenta"))))
    (laravel-attach m1 'roles (list admin editor))
    ;; Duplicate attach is idempotent
    (laravel-attach m1 'roles admin)
    (let ((loaded (laravel-first
                   (thread-first (member-query)
                                 (laravel-with 'roles)
                                 (laravel-with-count 'roles)))))
      (should (= (plist-get loaded :roles_count) 2))
      (should (= (length (plist-get loaded :roles)) 2)))
    ;; Sync replaces editor with viewer
    (let ((synced (laravel-sync m1 'roles (list admin viewer))))
      (should (= (length (plist-get synced :attached)) 1))
      (should (= (length (plist-get synced :detached)) 1)))
    ;; INNER JOIN query across members -> member_role -> roles
    (let ((joined (laravel-get
                   (thread-first (laravel-table 'members)
                                 (laravel-select 'members.name 'roles.name)
                                 (laravel-join 'member_role 'members.id 'member_role.member_id)
                                 (laravel-join 'roles 'roles.id 'member_role.role_id)
                                 (laravel-where 'roles.name "viewer")))))
      (should (= (length joined) 1)))))

;;; 7. Resilient Queues, Job Chains, DI `:inject', Feature Flags, SSE & Processes

(defvar test--flaky-should-fail t)
(defvar test--chain-log nil)

(laravel-defjob test--flaky-job (label)
  (:tries 2 :backoff (30))
  (when test--flaky-should-fail
    (error "Simulated transient outage for %s" label))
  (push (concat "ok:" label) test--chain-log))

(laravel-defjob test--step-job (step-name)
  (push step-name test--chain-log))

(laravel-defhandler test--di-and-sse-handler (_req)
  (:inject ((greeter greeting-service)
            (req-id request-trace)))
  (laravel-response-sse
   (list (list :id "1" :event "hello"
               :data (list :msg (funcall greeter "Emacs")
                           :trace req-id)))))

(laravel-deftest test-resilient-queues-chains-di-flags-sse-and-processes ()
  (laravel-failed-jobs-create-table)
  (setf (laravel-app-queue-driver (laravel-app)) 'database)
  (setq test--flaky-should-fail t
        test--chain-log nil)

  ;; 1. Job fails attempt #1 -> backed off 30s -> fails attempt #2 -> moves to failed_jobs
  (laravel-dispatch-job 'test--flaky-job '("billing"))
  (laravel-queue-work)
  (should (null (laravel-failed-jobs)))
  ;; Before 30s backoff elapses, worker does nothing
  (laravel-travel 10
    (should (= (laravel-queue-work) 0)))
  ;; After 30s backoff, attempt #2 fails and records in `failed_jobs'
  (laravel-travel 35
    (should (= (laravel-queue-work) 1))
    (should (= (length (laravel-failed-jobs)) 1)))
  ;; Fix outage, run `laravel-queue-retry', and verify job succeeds!
  (setq test--flaky-should-fail nil)
  (should (= (laravel-queue-retry 'all) 1))
  (should (null (laravel-failed-jobs)))
  (laravel-queue-work)
  (should (equal test--chain-log '("ok:billing")))

  ;; 2. Sequential Job Chain (`laravel-dispatch-chain')
  (setq test--chain-log nil)
  (laravel-dispatch-chain '((test--step-job "step-1")
                            (test--step-job "step-2")
                            (test--step-job "step-3")))
  (laravel-queue-work)
  (laravel-queue-work)
  (laravel-queue-work)
  (should (equal (nreverse test--chain-log) '("step-1" "step-2" "step-3")))

  ;; 3. DI Container (`laravel-singleton' + `laravel-scoped' + `:inject') & SSE Response
  (laravel-singleton 'greeting-service (lambda (_app) (lambda (who) (format "Hello, %s!" who))))
  (let ((seq 0))
    (laravel-scoped 'request-trace (lambda (_app) (format "req-%d" (cl-incf seq)))))
  (laravel-routes :web
    (GET "/sse" #'test--di-and-sse-handler))
  (let ((sse-res (laravel-test-get "/sse")))
    (laravel-assert-ok sse-res)
    (laravel-assert-header sse-res "Content-Type" "text/event-stream; charset=utf-8")
    (laravel-assert-see sse-res "event: hello")
    (laravel-assert-see sse-res "Hello, Emacs!")
    (laravel-assert-see sse-res "req-1"))

  ;; 4. Pennant Feature Flags (per-user resolution + manual override)
  (laravel-define-feature 'new-dashboard
    (lambda (user)
      (and user (string-suffix-p "@vip.example.com" (or (plist-get user :email) "")))))
  (let ((vip '(:_model user :id 10 :email "cto@vip.example.com"))
        (reg '(:_model user :id 11 :email "dev@example.com")))
    (should (laravel-feature-active-p 'new-dashboard vip))
    (should-not (laravel-feature-active-p 'new-dashboard reg))
    (laravel-feature-activate 'new-dashboard reg)
    (should (laravel-feature-active-p 'new-dashboard reg))
    (laravel-feature-deactivate 'new-dashboard vip)
    (should-not (laravel-feature-active-p 'new-dashboard vip)))

  ;; 5. Subprocess Runner (real execution & `Process::fake')
  (let ((real (laravel-process-run '("printf" "hello-%s" "elisp"))))
    (should (plist-get real :ok))
    (should (equal (plist-get real :stdout) "hello-elisp")))
  (laravel-fake-processes
   `(("git rev-parse *" . ,(laravel-fake-process-result "deadbeef\n" "" 0))))
  (let ((faked (laravel-process-run '("git" "rev-parse" "--short" "HEAD"))))
    (should (equal (string-trim (plist-get faked :stdout)) "deadbeef"))
    (laravel-assert-process-ran "git rev-parse *")))

(provide 'advanced-test)
;;; advanced-test.el ends here
