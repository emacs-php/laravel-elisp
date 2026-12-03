;;; comments.el --- Comment handler for image posts -*- lexical-binding: t; -*-

;;; Code:

(require 'subr-x)
(require 'laravel-core)
(require 'laravel-http)
(require 'laravel-middleware)
(require 'laravel-validation)
(require 'laravel-model)

(defun gallery-comments-store (req)
  "Add a comment to an uploaded image post."
  (let* ((post (laravel-from-route 'image-post 'post req))
         (input (laravel-validate req
                  '((author :nullable :string (:max 64))
                    (body   :required :string (:max 500)))))
         (author (let ((a (string-trim (or (plist-get input :author) ""))))
                   (if (string-empty-p a) "Anonymous" a)))
         (comment (image-comment-create
                   (list :image_post_id (plist-get post :id)
                         :author author
                         :body (string-trim (plist-get input :body))))))
    (if (laravel-request-wants-json-p req)
        (laravel-response-json (list :comment comment) 201)
      (laravel-session-flash :status "コメントを投稿しました。" req)
      (laravel-redirect (format "/posts/%d" (plist-get post :id))))))

(provide 'gallery-handler-comments)
;;; comments.el ends here
