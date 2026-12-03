;;; migrations.el --- Database migrations for image gallery board -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-db)

(defun gallery-migrations ()
  "Return ordered migrations for the image upload board."
  (list
   (laravel-migration-entry
    "0001_01_01_000000_create_image_posts_table"
    (lambda ()
      (laravel-schema-create 'image_posts
        (lambda (table)
          (laravel-bp-id table)
          (laravel-bp-string table 'title)
          (laravel-bp-string table 'author :default "Anonymous")
          (laravel-bp-text table 'caption :nullable t)
          (laravel-bp-string table 'image_path)
          (laravel-bp-string table 'original_name)
          (laravel-bp-string table 'mime_type)
          (laravel-bp-integer table 'file_size)
          (laravel-bp-integer table 'likes :default 0)
          (laravel-bp-timestamps table))))
    (lambda ()
      (laravel-schema-drop-if-exists 'image_posts)))

   (laravel-migration-entry
    "0001_01_01_000001_create_image_comments_table"
    (lambda ()
      (laravel-schema-create 'image_comments
        (lambda (table)
          (laravel-bp-id table)
          (laravel-bp-foreign-id table 'image_post_id)
          (laravel-bp-string table 'author :default "Anonymous")
          (laravel-bp-text table 'body)
          (laravel-bp-timestamps table))))
    (lambda ()
      (laravel-schema-drop-if-exists 'image_comments)))))

(provide 'gallery-migrations)
;;; migrations.el ends here
