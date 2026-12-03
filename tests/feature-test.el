;;; feature-test.el --- Full-stack HTTP feature tests -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'test-helper)

(laravel-deftest the-welcome-page-renders-inertia ()
                 (thread-first (laravel-test-get "/")
                               (laravel-assert-ok)
                               (laravel-assert-inertia "Welcome")
                               (laravel-assert-inertia-prop 'laravelVersion laravel-version)))

(laravel-deftest the-api-reports-laravels-version ()
                 (thread-first (laravel-test-get-json "/api/version")
                               (laravel-assert-ok)
                               (laravel-assert-json (list :laravel laravel-version :emacs emacs-version))))

(laravel-deftest guests-cannot-create-posts ()
                 ;; First GET to obtain session & XSRF token, then POST without auth
                 (laravel-test-get "/")
                 (thread-first (laravel-test-post "/posts" '(:title "Unauth" :body "Blocked"))
                               (laravel-assert-redirect "/login"))
                 (thread-first (laravel-test-post-json "/posts" '(:title "Unauth" :body "Blocked"))
                               (laravel-assert-unauthorized)))

(laravel-deftest authenticated-users-can-create-update-publish-and-delete-posts ()
                 (let ((author (laravel-factory 'user :state '(:name "Author" :email "author@example.com")))
                       (other  (laravel-factory 'user :state '(:name "Other" :email "other@example.com"))))
                   (laravel-test-acting-as author)

                   ;; Validation errors return 422 on JSON
                   (thread-first (laravel-test-post-json "/posts" '(:title "" :body ""))
                                 (laravel-assert-validation-errors 'title 'body))

                   ;; Valid creation
                   (thread-first (laravel-test-post-json "/posts" '(:title "Hello Elisp" :body "Full stack!"))
                                 (laravel-assert-created)
                                 (laravel-assert-json-path "post.title" "Hello Elisp"))

                   (laravel-assert-database-has 'posts '(:title "Hello Elisp"))

                   (let ((post (laravel-first (laravel-where (post-query) 'title "Hello Elisp"))))
                     ;; Inertia XHR visit to /posts/{post}
                     (let ((inertia-client (laravel-test-with-inertia
                                            (laravel-test-new-client (laravel-app) nil))))
                       (thread-first (laravel-test-get (format "/posts/%d" (plist-get post :id)) inertia-client)
                                     (laravel-assert-ok)
                                     (laravel-assert-inertia "Posts/Show")))

                     ;; Another user cannot update or delete (policy returns 403)
                     (laravel-test-acting-as other)
                     (thread-first (laravel-test-put (format "/posts/%d" (plist-get post :id))
                                                     '(:title "Hacked" :body "Nope")
                                                     nil
                                                     '(("Accept" . "application/json")))
                                   (laravel-assert-forbidden))

                     ;; Author can publish -> dispatches event and queues job
                     (laravel-test-acting-as author)
                     (laravel-fake-events)
                     (laravel-fake-queue)
                     (thread-first (laravel-test-post-json (format "/posts/%d/publish" (plist-get post :id)))
                                   (laravel-assert-ok))
                     (laravel-assert-event-dispatched 'post-published)
                     (laravel-assert-job-pushed 'notify-subscribers)

                     ;; Author can delete
                     (thread-first (laravel-test-delete (format "/posts/%d" (plist-get post :id))
                                                        nil nil '(("Accept" . "application/json")))
                                   (laravel-assert-no-content))
                     (laravel-assert-database-missing 'posts (list :id (plist-get post :id))))))

(laravel-deftest csrf-token-is-enforced-on-web-mutations ()
                 (let ((user (laravel-factory 'user)))
                   ;; Establish session via GET /
                   (laravel-test-get "/")
                   (laravel-test-acting-as user)
                   ;; Send POST with explicit bogus X-CSRF-TOKEN
                   (thread-first (laravel-test-post "/posts"
                                                    '(:title "CSRF" :body "Test")
                                                    nil
                                                    '(("X-XSRF-TOKEN" . "wrong-token")
                                                      ("Accept" . "application/json")))
                                 (laravel-assert-status 419))))

(laravel-deftest missing-route-model-returns-404 ()
                 (thread-first (laravel-test-get-json "/posts/99999")
                               (laravel-assert-not-found)))

(laravel-deftest users-can-register-login-and-logout-with-database-sessions ()
  (setf (laravel-app-session-driver (laravel-app)) 'database)
  ;; Obtain initial CSRF cookie
  (laravel-test-get "/")
  ;; Register new user
  (thread-first (laravel-test-post-json
                 "/register"
                 '(:name "Kenta"
                   :email "kenta@example.com"
                   :password "supersecret"
                   :password_confirmation "supersecret"))
                (laravel-assert-created)
                (laravel-assert-json-path "user.email" "kenta@example.com"))
  ;; Password must never be serialized
  (let* ((me (laravel-test-get-json "/me"))
         (parsed (laravel-test-response-json me)))
    (laravel-assert-ok me)
    (should (null (plist-get (plist-get parsed :user) :password))))
  ;; Logout
  (thread-first (laravel-test-post-json "/logout")
                (laravel-assert-no-content))
  (thread-first (laravel-test-get-json "/me")
                (laravel-assert-unauthorized))
  ;; Login with wrong password fails 422
  (thread-first (laravel-test-post-json
                 "/login"
                 '(:email "kenta@example.com" :password "wrong-pass"))
                (laravel-assert-validation-errors 'email))
  ;; Login with valid password succeeds and persists session in SQLite
  (thread-first (laravel-test-post-json
                 "/login"
                 '(:email "kenta@example.com" :password "supersecret"))
                (laravel-assert-ok)
                (laravel-assert-json-path "user.name" "Kenta"))
  (should (= (laravel-count (laravel-table 'sessions)) 1)))

(laravel-deftest static-files-and-cors-and-rate-limiting ()
  ;; Static file in public/
  (thread-first (laravel-test-get "/robots.txt")
                (laravel-assert-ok)
                (laravel-assert-see "User-agent: *"))
  ;; Traversal attempt returns 404
  (thread-first (laravel-test-get "/../bootstrap/app.el")
                (laravel-assert-not-found))
  ;; API includes CORS headers
  (let ((res (laravel-test-get-json "/api/version")))
    (laravel-assert-ok res)
    (should (equal (cdr (assoc "Access-Control-Allow-Origin" (laravel-response-headers res)))
                   "*")))
  ;; Rate limiting middleware with time-travel recovery
  (let ((app (laravel-configure :env "testing")))
    (laravel-with-app app
      (laravel-routes :api
        (GET "/limited" (lambda (_req) (laravel-response-json '(:ok t)))
             :middleware (list (laravel-throttle 2 60))))
      (let ((client (laravel-test-new-client app nil)))
        (thread-first (laravel-test-get-json "/api/limited" client) (laravel-assert-ok))
        (thread-first (laravel-test-get-json "/api/limited" client) (laravel-assert-ok))
        (thread-first (laravel-test-get-json "/api/limited" client) (laravel-assert-status 429))
        (laravel-travel 61
          (thread-first (laravel-test-get-json "/api/limited" client) (laravel-assert-ok)))))))

(provide 'feature-test)
;;; feature-test.el ends here
