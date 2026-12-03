;;; image_post.el --- ImagePost model -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-model)

(laravel-defmodel image-post
  :table "image_posts"
  :relations '((has-many comments :model image-comment :foreign-key image_post_id)))

(provide 'gallery-model-image-post)
;;; image_post.el ends here
