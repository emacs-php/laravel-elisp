;;; api.el --- API routes for image gallery board -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-routing)
(require 'gallery-handler-posts)
(require 'gallery-handler-comments)
(require 'gallery-handler-likes)

(defun gallery-routes-api ()
  "Register stateless JSON API routes for the image upload board."
  (laravel-routes :api
    (GET "/posts" #'gallery-posts-index :name 'api.gallery.index)
    (POST "/posts" #'gallery-posts-store :name 'api.gallery.store)
    (GET "/posts/{post}" #'gallery-posts-show :name 'api.gallery.show)
    (DELETE "/posts/{post}" #'gallery-posts-destroy :name 'api.gallery.destroy)
    (POST "/posts/{post}/comments" #'gallery-comments-store :name 'api.gallery.comments.store)
    (POST "/posts/{post}/like" #'gallery-likes-store :name 'api.gallery.likes.store)))

(provide 'gallery-routes-api)
;;; api.el ends here
