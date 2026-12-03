;;; post.el --- Post model, policy, and factory -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-core)
(require 'laravel-model)
(require 'laravel-auth)

(laravel-defmodel post
  :table "posts"
  :relations '((belongs-to user :model user :foreign-key user_id)))

(laravel-deffactory post
  (lambda (seq)
    (list :user_id 1
          :title (format "Post Title %d" seq)
          :body (format "Body content for post %d." seq)
          :votes 0
          :published_at nil)))

(defun app-register-post-policies (app)
  "Register authorization policies for `post' on APP."
  (laravel-define-policy 'post 'update
    (lambda (user post)
      (and user (= (plist-get user :id) (plist-get post :user_id))))
    app)
  (laravel-define-policy 'post 'delete
    (lambda (user post)
      (and user (= (plist-get user :id) (plist-get post :user_id))))
    app))

(provide 'app-model-post)
;;; post.el ends here
