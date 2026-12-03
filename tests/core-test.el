;;; core-test.el --- Core subsystem unit and integration tests -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'test-helper)

(ert-deftest test-crypt-hashing-and-signing ()
  (let ((app (laravel-configure :key "base64:dGVzdC1zZWNyZXQta2V5LWZvci1sYXJhdmVsLWVsaXNw")))
    (laravel-with-app app
      (let* ((hash (laravel-hash-make "secret-password" 4))
             (signed (laravel-sign "session-42")))
        (should (laravel-hash-check "secret-password" hash))
        (should-not (laravel-hash-check "wrong-password" hash))
        (should (equal (laravel-verify signed) "session-42"))
        (should-not (laravel-verify (concat signed "tampered")))))))

(ert-deftest test-validation-rules-and-coercion ()
  (let ((data (laravel-validate
               '(:title "Hello Emacs" :votes "42" :email "dev@example.com" :active "true")
               '((title :required :string (:min 3) (:max 50))
                 (votes :required :integer (:min 10))
                 (email :required :email)
                 (active :boolean)))))
    (should (equal (plist-get data :title) "Hello Emacs"))
    (should (= (plist-get data :votes) 42))
    (should (eq (plist-get data :active) t)))
  (let ((err (should-error
              (laravel-validate '(:title "" :email "bad")
                                '((title :required) (email :email)))
              :type 'laravel-validation-error)))
    (should (= (nth 1 err) 422))
    (should (assoc "title" (nth 2 err)))
    (should (assoc "email" (nth 2 err)))))

(laravel-deftest test-migrations-rollback-and-query-builder ()
                 (should (laravel-schema-has-table-p 'users))
                 (should (laravel-schema-has-table-p 'posts))
                 (let* ((alice (laravel-factory 'user :state '(:name "Alice" :email "alice@example.com")))
                        (bob (laravel-factory 'user :state '(:name "Bob" :email "bob@example.com"))))
                   (should (equal (plist-get alice :name) "Alice"))
                   (should (null (plist-get (laravel-model-serialize alice) :password)))
                   (post-create (list :user_id (plist-get alice :id) :title "Elisp Rocks" :body "Yes" :votes 150))
                   (post-create (list :user_id (plist-get bob :id) :title "Draft" :body "No" :votes 5))
                   (let ((popular (thread-first (post-query)
                                                (laravel-where 'votes '> 100)
                                                (laravel-with 'user)
                                                (laravel-get))))
                     (should (= (length popular) 1))
                     (should (equal (plist-get (car popular) :title) "Elisp Rocks"))
                     (should (equal (plist-get (plist-get (car popular) :user) :name) "Alice")))
                   ;; Eager-load has-many + with-count on users
                   (let ((users (thread-first (user-query)
                                              (laravel-with 'posts)
                                              (laravel-with-count 'posts)
                                              (laravel-order-by 'id 'asc)
                                              (laravel-get))))
                     (should (= (length users) 2))
                     (should (= (plist-get (car users) :posts_count) 1))
                     (should (= (length (plist-get (car users) :posts)) 1)))
                   ;; Rollback last migration drops posts table
                   (let ((rolled (laravel-migrate-rollback)))
                     (should (member "0001_01_01_000003_create_posts_table" rolled))
                     (should-not (laravel-schema-has-table-p 'posts)))))

(laravel-deftest test-cache-expiration-with-time-travel ()
  (laravel-cache-put 'greeting "hello" (laravel-minutes 5))
  (should (equal (laravel-cache-get 'greeting) "hello"))
  (laravel-travel (laravel-minutes 4)
    (should (equal (laravel-cache-get 'greeting) "hello")))
  (laravel-travel (laravel-minutes 6)
    (should (null (laravel-cache-get 'greeting)))))

(ert-deftest test-sexp-html-and-file-views ()
  (let ((app (funcall laravel-test-app-factory)))
    (laravel-with-app app
      (let* ((xss "<script>alert(1)</script>")
             (html (let ((items '("First" "Second")))
                     (laravel-html
                      (div :class "card"
                           (h1 "Posts")
                           (p xss)
                           (ul (each (it items) (li it))))))))
        (should (string-match-p "&lt;script&gt;alert(1)&lt;/script&gt;" html))
        (should (string-match-p "<li>First</li><li>Second</li>" html)))
      (let ((rendered (laravel-view-render-string
                       (laravel-view "posts.index"
                                     :title "Blog"
                                     :heading "All Posts"
                                     :posts (list (list :title "Hello <World>"))))))
        (should (string-match-p "<title>Blog</title>" rendered))
        (should (string-match-p "<h1>All Posts</h1>" rendered))
        (should (string-match-p "<li>Hello &lt;World&gt;</li>" rendered))))))

(laravel-deftest test-database-queue-and-scheduler ()
  (setf (laravel-app-queue-driver (laravel-app)) 'database)
  (let ((ran-log nil))
    (laravel-defjob record-test-job (msg)
      (push msg ran-log))
    (laravel-dispatch-job 'record-test-job '("alpha"))
    (laravel-dispatch-job 'record-test-job '("beta"))
    (should (null ran-log))
    (should (= (laravel-queue-work 1) 1))
    (should (equal ran-log '("alpha")))
    (should (= (laravel-queue-work) 1))
    (should (equal ran-log '("beta" "alpha"))))
  (let ((ticks 0))
    (laravel-schedule-task 'heartbeat 60 (lambda () (cl-incf ticks)))
    (should (equal (laravel-schedule-run) '(heartbeat)))
    (should (= ticks 1))
    ;; Running immediately again should not fire
    (should (null (laravel-schedule-run)))
    (laravel-travel 65
      (should (equal (laravel-schedule-run) '(heartbeat)))
      (should (= ticks 2)))))

(ert-deftest test-aes-256-gcm-encryption ()
  (let ((app (laravel-configure :key "base64:dGVzdC1zZWNyZXQta2V5LWZvci1sYXJhdmVsLWVsaXNw")))
    (laravel-with-app app
      (let* ((ct (laravel-encrypt-string "sensitive-api-token"))
             (pt (laravel-decrypt-string ct)))
        (should (equal pt "sensitive-api-token"))
        (should-not (string-match-p "sensitive-api-token" ct))
        (should-error (laravel-decrypt-string (concat ct "x")) :type 'laravel-error)))))

(provide 'core-test)
;;; core-test.el ends here
