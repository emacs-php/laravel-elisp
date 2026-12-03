;;; likes.el --- Sub-resource handler for liking an image post -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel)

(laravel-defhandler gallery-likes-store (req)
  "Increment like counter on an image post."
  (:route-models ((post image-post :param post)))
  (let ((id (plist-get post :id)))
    (laravel-increment (laravel-where (image-post-query) 'id id) 'likes 1)
    (laravel-respond-updated
     (list :post (image-post-find id))
     :req req
     :redirect (format "/posts/%d" id))))

(provide 'gallery-handler-likes)
;;; likes.el ends here
