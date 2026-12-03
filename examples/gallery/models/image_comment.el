;;; image_comment.el --- ImageComment model -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-model)

(laravel-defmodel image-comment
  :table "image_comments"
  :relations '((belongs-to post :model image-post :foreign-key image_post_id)))

(provide 'gallery-model-image-comment)
;;; image_comment.el ends here
