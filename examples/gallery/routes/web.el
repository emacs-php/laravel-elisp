;;; web.el --- Web routes for image gallery board -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-routing)
(require 'gallery-handler-posts)
(require 'gallery-handler-comments)
(require 'gallery-handler-likes)

(defun gallery-routes-web ()
  "Register web routes for the image upload board."
  (laravel-routes :web
    (GET "/" #'gallery-posts-index :name 'gallery.index)
    (POST "/posts" #'gallery-posts-store :name 'gallery.store)
    (GET "/posts/{post}" #'gallery-posts-show :name 'gallery.show)
    (DELETE "/posts/{post}" #'gallery-posts-destroy :name 'gallery.destroy)
    (POST "/posts/{post}/comments" #'gallery-comments-store :name 'gallery.comments.store)
    (POST "/posts/{post}/like" #'gallery-likes-store :name 'gallery.likes.store)))

(provide 'gallery-routes-web)
;;; web.el ends here
