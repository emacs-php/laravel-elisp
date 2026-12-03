;;; posts.el --- Resource handler for posts -*- lexical-binding: t; -*-

;;; Code:

(require 'cl-lib)
(require 'laravel-core)
(require 'laravel-http)
(require 'laravel-routing)
(require 'laravel-validation)
(require 'laravel-db)
(require 'laravel-model)
(require 'laravel-auth)
(require 'laravel-inertia)

(defun app-posts-index (req)
  "List published and draft posts."
  (let ((posts (thread-first (post-query)
                             (laravel-with 'user)
                             (laravel-latest 'created_at)
                             (laravel-order-by 'id 'desc)
                             (laravel-get))))
    (if (laravel-request-wants-json-p req)
        (laravel-response-json (list :posts posts))
      (laravel-inertia-render "Posts/Index" :posts posts))))

(defun app-posts-show (req)
  "Show a single post by route model binding."
  (let ((post (laravel-from-route 'post 'post req)))
    (if (laravel-request-wants-json-p req)
        (laravel-response-json (list :post post))
      (laravel-inertia-render "Posts/Show" :post post))))

(defun app-posts-store (req)
  "Validate and store a new post."
  (unless (laravel-auth-check req)
    (laravel-abort 401 "Unauthenticated."))
  (let* ((input (laravel-validate req
                  '((title :required :string (:max 255))
                    (body  :required :string))))
         (user (laravel-auth-user req))
         (post (post-create
                (list :user_id (plist-get user :id)
                      :title (plist-get input :title)
                      :body (plist-get input :body)
                      :votes 0))))
    (if (laravel-request-wants-json-p req)
        (laravel-response-json (list :post post) 201)
      (laravel-redirect-route 'posts.show (list :post post)))))

(defun app-posts-update (req)
  "Authorize, validate, and update an existing post."
  (let ((post (laravel-from-route 'post 'post req)))
    (laravel-authorize 'update post)
    (let* ((input (laravel-validate req
                    '((title :required :string (:max 255))
                      (body  :required :string))))
           (updated (post-update post input)))
      (if (laravel-request-wants-json-p req)
          (laravel-response-json (list :post updated))
        (laravel-redirect-route 'posts.show (list :post updated))))))

(defun app-posts-destroy (req)
  "Authorize and delete an existing post."
  (let ((post (laravel-from-route 'post 'post req)))
    (laravel-authorize 'delete post)
    (post-delete post)
    (if (laravel-request-wants-json-p req)
        (laravel-make-response :status 204 :body "")
      (laravel-redirect-route 'posts.index))))

(provide 'app-handler-posts)
;;; posts.el ends here
