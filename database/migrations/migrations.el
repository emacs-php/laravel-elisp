;;; migrations.el --- Application database migrations -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-db)
(require 'laravel-middleware)

(defun app-migrations ()
  "Return the ordered list of application migrations."
  (list
   (laravel-migration-entry
    "0001_01_01_000000_create_users_table"
    (lambda ()
      (laravel-schema-create 'users
        (lambda (table)
          (laravel-bp-id table)
          (laravel-bp-string table 'name)
          (laravel-bp-string table 'email :unique t)
          (laravel-bp-timestamp table 'email_verified_at :nullable t)
          (laravel-bp-string table 'password)
          (laravel-bp-remember-token table)
          (laravel-bp-timestamps table)))
      (laravel-session-create-table))
    (lambda ()
      (laravel-schema-drop-if-exists 'sessions)
      (laravel-schema-drop-if-exists 'users)))

   (laravel-migration-entry
    "0001_01_01_000001_create_cache_table"
    (lambda ()
      (laravel-schema-create 'cache
        (lambda (table)
          (laravel-bp-string table 'key :unique t)
          (laravel-bp-text table 'value)
          (laravel-bp-integer table 'expiration))))
    (lambda ()
      (laravel-schema-drop-if-exists 'cache)))

   (laravel-migration-entry
    "0001_01_01_000002_create_jobs_table"
    (lambda ()
      (laravel-schema-create 'jobs
        (lambda (table)
          (laravel-bp-id table)
          (laravel-bp-string table 'queue)
          (laravel-bp-text table 'payload)
          (laravel-bp-integer table 'attempts :default 0)
          (laravel-bp-integer table 'available_at)
          (laravel-bp-integer table 'created_at))))
    (lambda ()
      (laravel-schema-drop-if-exists 'jobs)))

   (laravel-migration-entry
    "0001_01_01_000003_create_posts_table"
    (lambda ()
      (laravel-schema-create 'posts
        (lambda (table)
          (laravel-bp-id table)
          (laravel-bp-foreign-id table 'user_id)
          (laravel-bp-string table 'title)
          (laravel-bp-text table 'body)
          (laravel-bp-integer table 'votes :default 0)
          (laravel-bp-timestamp table 'published_at :nullable t)
          (laravel-bp-timestamps table))))
    (lambda ()
      (laravel-schema-drop-if-exists 'posts)))))

(provide 'app-migrations)
;;; migrations.el ends here
