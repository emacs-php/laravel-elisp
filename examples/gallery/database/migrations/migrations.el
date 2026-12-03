;;; migrations.el --- Database migrations for image gallery board -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-db)

(laravel-defmigrations gallery-migrations
  ("0001_01_01_000000_create_image_posts_table"
   (create-table image_posts
     (id)
     (string title)
     (string author :default "Anonymous")
     (text caption :nullable t)
     (string image_path)
     (string original_name)
     (string mime_type)
     (integer file_size)
     (integer likes :default 0)
     (timestamps)))

  ("0001_01_01_000001_create_image_comments_table"
   (create-table image_comments
     (id)
     (foreign-id image_post_id :references (image_posts id) :cascade-on-delete t)
     (string author :default "Anonymous")
     (text body)
     (timestamps))))

(provide 'gallery-migrations)
;;; migrations.el ends here
