;;; published_posts.el --- Sub-resource handler for publishing posts -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-core)
(require 'laravel-http)
(require 'laravel-routing)
(require 'laravel-model)
(require 'laravel-auth)
(require 'laravel-async)

(defun app-published-posts-store (req)
  "Publish a post, dispatch domain event, and queue notification job."
  (let ((post (laravel-from-route 'post 'post req)))
    (laravel-authorize 'update post)
    (let ((published (post-update post (list :published_at (laravel-now-sql)))))
      (laravel-dispatch 'post-published (list :post_id (plist-get published :id)))
      (laravel-dispatch-job 'notify-subscribers (list (plist-get published :id)))
      (if (laravel-request-wants-json-p req)
          (laravel-response-json (list :post published))
        (laravel-redirect-route 'posts.show (list :post published))))))

(provide 'app-handler-published-posts)
;;; published_posts.el ends here
