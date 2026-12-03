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

(laravel-defmodel note
  :table "notes"
  :soft-deletes t
  :scopes `((pinned . ,(lambda (qb) (laravel-where qb 'pinned 1))))
  :hooks (list :creating (lambda (attrs)
                           (plist-put (copy-sequence attrs)
                                      :slug (laravel-slug (plist-get attrs :title))))))

(laravel-deftest test-soft-deletes-scopes-hooks-and-schema-alter ()
  (laravel-schema-create 'notes
    (lambda (table)
      (laravel-bp-id table)
      (laravel-bp-string table 'title)
      (laravel-bp-string table 'slug)
      (laravel-bp-boolean table 'pinned :default 0)
      (laravel-bp-timestamps table)
      (laravel-bp-soft-deletes table)))
  ;; Alter table via laravel-schema-table
  (laravel-schema-table 'notes
    (lambda (table)
      (laravel-bp-string table 'category :nullable t)))
  (let ((n1 (note-create '(:title "Emacs Note" :pinned 1 :category "dev")))
        (n2 (note-create '(:title "Normal Note" :pinned 0))))
    ;; :creating hook generated slug
    (should (equal (plist-get n1 :slug) "emacs-note"))
    (should (equal (plist-get n1 :category) "dev"))
    ;; Named scope
    (should (= (length (laravel-get (laravel-scope (note-query) 'pinned))) 1))
    ;; Soft delete hides n2 from default queries
    (note-delete n2)
    (should (= (laravel-count (note-query)) 1))
    (should (= (laravel-count (laravel-with-trashed (note-query))) 2))
    (should (= (laravel-count (laravel-only-trashed (note-query))) 1))
    ;; Restore brings n2 back
    (laravel-model-restore 'note n2)
    (should (= (laravel-count (note-query)) 2))
    ;; Force delete permanently removes n2
    (laravel-model-force-delete 'note n2)
    (should (= (laravel-count (laravel-with-trashed (note-query))) 1))
    ;; first-or-create and update-or-create
    (let ((found (laravel-model-first-or-create 'note '(:slug "emacs-note") '(:title "Ignored"))))
      (should (= (plist-get found :id) (plist-get n1 :id))))
    (let ((upserted (laravel-model-update-or-create 'note '(:slug "emacs-note") '(:title "Updated Note"))))
      (should (equal (plist-get upserted :title) "Updated Note")))))

(laravel-deftest test-extended-validation-rules ()
  (laravel-factory 'user :state '(:email "taken@example.com"))
  (let ((ok (laravel-validate
             '(:site "https://laravel.com"
               :id "550e8400-e29b-41d4-a716-446655440000"
               :code "emacs_php-1"
               :email "fresh@example.com"
               :user_id 1
               :pw "secret123"
               :pw2 "secret123"
               :alt "different")
             '((site :required :url)
               (id :required :uuid)
               (code :required :alpha-dash)
               (email :required :email (:unique users email))
               (user_id :required :integer (:exists users id))
               (pw :required)
               (pw2 :required (:same pw))
               (alt :required (:different pw))))))
    (should (equal (plist-get ok :site) "https://laravel.com")))
  (let ((err (should-error
              (laravel-validate
               '(:site "not-a-url" :email "taken@example.com" :user_id 999)
               '((site :url)
                 (email (:unique users email))
                 (user_id (:exists users id))))
              :type 'laravel-validation-error)))
    (should (assoc "site" (nth 2 err)))
    (should (assoc "email" (nth 2 err)))
    (should (assoc "user_id" (nth 2 err)))))

(ert-deftest test-artisan-code-generators ()
  (let* ((tmp-dir (make-temp-file "laravel-gen-" t))
         (app (laravel-configure :base-path tmp-dir)))
    (unwind-protect
        (laravel-with-app app
          (let ((laravel-console-output-fn #'ignore))
            (laravel-run-command "make:model" '("comment") app)
            (laravel-run-command "make:handler" '("comments") app)
            (laravel-run-command "make:migration" '("create_comments_table") app)
            (laravel-run-command "make:job" '("send-digest") app)
            (laravel-run-command "make:test" '("comments") app))
          (should (file-exists-p (expand-file-name "models/comment.el" tmp-dir)))
          (should (file-exists-p (expand-file-name "handlers/comments.el" tmp-dir)))
          (should (file-exists-p (expand-file-name "jobs/send_digest.el" tmp-dir)))
          (should (file-exists-p (expand-file-name "tests/comments-test.el" tmp-dir)))
          (should (= (length (directory-files (expand-file-name "database/migrations" tmp-dir)
                                              nil "\\.el\\'"))
                     1)))
      (delete-directory tmp-dir t))))

(ert-deftest test-json-list-of-plists-encoding ()
  (let* ((one (laravel-json-encode (list :items (list (list :id 1 :title "Solo")))))
         (parsed (json-parse-string one :object-type 'plist :array-type 'list))
         (items (plist-get parsed :items)))
    (should (listp items))
    (should (= (length items) 1))
    (should (equal (plist-get (car items) :title) "Solo")))
  ;; True symbol-keyed alist still encodes as JSON object
  (let* ((obj (laravel-json-encode '((status . "ok") (count . 2))))
         (parsed (json-parse-string obj :object-type 'plist)))
    (should (equal (plist-get parsed :status) "ok"))
    (should (= (plist-get parsed :count) 2))))

(ert-deftest test-let-plist-and-validation-trim-default ()
  (let ((pl '(:id 7 :title "Hi" :count 0 :bio nil)))
    (laravel-let-plist (id
                        (title "Fallback")
                        (count 99)
                        (bio "N/A")
                        (missing "Default")
                        (aliased :title "None"))
        pl
      (should (= id 7))
      (should (equal title "Hi"))
      ;; 0 is preserved, while nil (SQL NULL) and missing keys use defaults
      (should (= count 0))
      (should (equal bio "N/A"))
      (should (equal missing "Default"))
      (should (equal aliased "Hi"))))
  (let ((validated (laravel-validate
                    '(:name "   " :title "  Clean Title  ")
                    '((name :nullable :string :trim (:default "Anonymous"))
                      (title :required :string :trim)))))
    (should (equal (plist-get validated :name) "Anonymous"))
    (should (equal (plist-get validated :title) "Clean Title"))))

(laravel-defmigrations test--sample-migrations
  ("9999_01_01_000001_create_tags_and_taggables"
   (create-table tags
     (id)
     (string slug :unique t)
     (timestamps))
   (create-table taggables
     (id)
     (foreign-id tag_id :references (tags id) :cascade-on-delete t)
     (integer post_id :index t))))

(laravel-deftest test-defmigrations-and-reversible-down ()
  (setf (laravel-app-migrations (laravel-app))
        (append (laravel-app-migrations (laravel-app))
                (test--sample-migrations)))
  (laravel-migrate)
  (should (laravel-schema-has-table-p 'tags))
  (should (laravel-schema-has-table-p 'taggables))
  (let ((rolled (laravel-migrate-rollback)))
    (should (member "9999_01_01_000001_create_tags_and_taggables" rolled))
    (should-not (laravel-schema-has-table-p 'taggables))
    (should-not (laravel-schema-has-table-p 'tags))))

(laravel-defhandler test--scoped-post-update (req)
  "Test handler exercising route-models, belongs-to, validate, and bind."
  (:route-models ((owner user :param "user")
                  (item post :param "post" :belongs-to (owner :user_id)))
   :validate ((title :required :string :trim (:max 80)))
   :bind ((new-title :title)))
  (let ((updated (post-update (plist-get item :id) (list :title new-title))))
    (laravel-respond-updated updated
                             :req req
                             :redirect (format "/users/%d" (plist-get owner :id))
                             :flash "Saved.")))

(laravel-deftest test-defhandler-and-respond-helpers ()
  (let ((html-called nil))
    (laravel-routes :api
      (GET "/test-respond"
           (lambda (req)
             (laravel-respond
               :req req
               :json '(:ok t)
               :html (progn (setq html-called t) "<h1>HTML</h1>"))))
      (PUT "/test-users/{user}/posts/{post}" #'test--scoped-post-update))
    ;; JSON request should NOT evaluate lazy :html branch
    (laravel-assert-ok (laravel-test-get-json "/api/test-respond"))
    (should-not html-called))
  (let* ((alice (laravel-factory 'user :state '(:name "Alice" :email "a@example.com")))
         (bob (laravel-factory 'user :state '(:name "Bob" :email "b@example.com")))
         (p1 (post-create (list :user_id (plist-get alice :id) :title "Old" :body "Body" :votes 0))))
    ;; Belongs-to mismatch automatically returns 404
    (laravel-assert-status
     (laravel-test-put-json
      (format "/api/test-users/%d/posts/%d" (plist-get bob :id) (plist-get p1 :id))
      '(:title "Hijack"))
     404)
    ;; Matching owner trims input, updates post, and negotiates JSON response
    (let ((res (laravel-test-put-json
                (format "/api/test-users/%d/posts/%d" (plist-get alice :id) (plist-get p1 :id))
                '(:title "  Fresh Title  "))))
      (laravel-assert-ok res)
      (laravel-assert-json res '(:title "Fresh Title")))))

(provide 'core-test)
;;; core-test.el ends here
