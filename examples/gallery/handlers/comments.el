;;; comments.el --- Comment handler for image posts -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel)

(laravel-defhandler gallery-comments-store (req)
  "Add a comment to an uploaded image post."
  (:route-models ((post image-post :param post))
   :validate ((author :nullable :string :trim (:default "Anonymous") (:max 64))
              (body   :required :string :trim (:max 500)))
   :bind (author body))
  (let ((comment (image-comment-create
                  (list :image_post_id (plist-get post :id)
                        :author author
                        :body body))))
    (laravel-respond-created
     (list :comment comment)
     :req req
     :redirect (format "/posts/%d" (plist-get post :id))
     :flash "コメントを投稿しました。")))

(provide 'gallery-handler-comments)
;;; comments.el ends here
