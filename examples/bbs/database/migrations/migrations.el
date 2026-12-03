;;; migrations.el --- Database migrations for 2ch-style BBS -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-db)

(defun bbs-migrations ()
  "Return ordered migrations for the BBS application."
  (list
   (laravel-migration-entry
    "0001_01_01_000000_create_boards_table"
    (lambda ()
      (laravel-schema-create 'boards
        (lambda (table)
          (laravel-bp-id table)
          (laravel-bp-string table 'slug :unique t)
          (laravel-bp-string table 'name)
          (laravel-bp-string table 'description :nullable t)
          (laravel-bp-string table 'default_name :default "名無しさん@お腹いっぱい。")
          (laravel-bp-timestamps table))))
    (lambda ()
      (laravel-schema-drop-if-exists 'boards)))

   (laravel-migration-entry
    "0001_01_01_000001_create_threads_table"
    (lambda ()
      (laravel-schema-create 'threads
        (lambda (table)
          (laravel-bp-id table)
          (laravel-bp-foreign-id table 'board_id)
          (laravel-bp-string table 'title)
          (laravel-bp-integer table 'res_count :default 1)
          (laravel-bp-timestamp table 'bumped_at)
          (laravel-bp-boolean table 'locked :default 0)
          (laravel-bp-timestamps table))))
    (lambda ()
      (laravel-schema-drop-if-exists 'threads)))

   (laravel-migration-entry
    "0001_01_01_000002_create_bbs_posts_table"
    (lambda ()
      (laravel-schema-create 'bbs_posts
        (lambda (table)
          (laravel-bp-id table)
          (laravel-bp-foreign-id table 'thread_id)
          (laravel-bp-integer table 'res_number)
          (laravel-bp-string table 'name)
          (laravel-bp-string table 'trip :nullable t)
          (laravel-bp-string table 'email :nullable t)
          (laravel-bp-string table 'author_id)
          (laravel-bp-text table 'body)
          (laravel-bp-timestamps table))))
    (lambda ()
      (laravel-schema-drop-if-exists 'bbs_posts)))))

(provide 'bbs-migrations)
;;; migrations.el ends here
