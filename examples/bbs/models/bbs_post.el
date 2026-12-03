;;; bbs_post.el --- BBS Post (res) model -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-model)

(laravel-defmodel bbs-post
  :table "bbs_posts"
  :relations '((belongs-to thread :model thread :foreign-key thread_id)))

(provide 'bbs-model-post)
;;; bbs_post.el ends here
