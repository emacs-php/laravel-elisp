;;; web.el --- Web routes for 2ch-style BBS -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-routing)
(require 'bbs-handler-boards)
(require 'bbs-handler-threads)
(require 'bbs-handler-posts)

(defun bbs-routes-web ()
  "Register web routes for the BBS."
  (laravel-routes :web
    (GET "/" #'bbs-boards-index :name 'boards.index)
    (GET "/b/{board}" #'bbs-boards-show :name 'boards.show)
    (POST "/b/{board}/threads" #'bbs-threads-store :name 'threads.store)
    (GET "/b/{board}/threads/{thread}" #'bbs-threads-show :name 'threads.show)
    (POST "/b/{board}/threads/{thread}/posts" #'bbs-posts-store :name 'posts.store)))

(provide 'bbs-routes-web)
;;; web.el ends here
