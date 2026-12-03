;;; api.el --- JSON API routes for 2ch-style BBS -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-routing)
(require 'bbs-handler-boards)
(require 'bbs-handler-threads)
(require 'bbs-handler-posts)

(defun bbs-routes-api ()
  "Register stateless JSON API routes for the BBS."
  (laravel-routes :api
    (GET "/boards" #'bbs-boards-index :name 'api.boards.index)
    (GET "/boards/{board}" #'bbs-boards-show :name 'api.boards.show)
    (POST "/boards/{board}/threads" #'bbs-threads-store :name 'api.threads.store)
    (GET "/boards/{board}/threads/{thread}" #'bbs-threads-show :name 'api.threads.show)
    (POST "/boards/{board}/threads/{thread}/posts" #'bbs-posts-store :name 'api.posts.store)))

(provide 'bbs-routes-api)
;;; api.el ends here
