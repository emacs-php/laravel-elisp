;;; likes.el --- Sub-resource handler for liking an image post -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-core)
(require 'laravel-http)
(require 'laravel-middleware)
(require 'laravel-db)
(require 'laravel-model)

(defun gallery-likes-store (req)
  "Increment like counter on an image post."
  (let* ((post (laravel-from-route 'image-post 'post req))
         (id (plist-get post :id)))
    (laravel-increment (laravel-where (image-post-query) 'id id) 'likes 1)
    (let ((updated (image-post-find id)))
      (if (laravel-request-wants-json-p req)
          (laravel-response-json (list :post updated))
        (laravel-redirect (format "/posts/%d" id))))))

(provide 'gallery-handler-likes)
;;; likes.el ends here
