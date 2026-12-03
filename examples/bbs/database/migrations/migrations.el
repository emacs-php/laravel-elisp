;;; migrations.el --- Database migrations for 2ch-style BBS -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-db)

(laravel-defmigrations bbs-migrations
  ("0001_01_01_000000_create_boards_table"
   (create-table boards
     (id)
     (string slug :unique t)
     (string name)
     (string description :nullable t)
     (string default_name :default "名無しさん@お腹いっぱい。")
     (timestamps)))

  ("0001_01_01_000001_create_threads_table"
   (create-table threads
     (id)
     (foreign-id board_id :references (boards id) :cascade-on-delete t)
     (string title)
     (integer res_count :default 1)
     (timestamp bumped_at)
     (boolean locked :default 0)
     (timestamps)))

  ("0001_01_01_000002_create_bbs_posts_table"
   (create-table bbs_posts
     (id)
     (foreign-id thread_id :references (threads id) :cascade-on-delete t)
     (integer res_number)
     (string name)
     (string trip :nullable t)
     (string email :nullable t)
     (string author_id)
     (text body)
     (timestamps))))

(provide 'bbs-migrations)
;;; migrations.el ends here
