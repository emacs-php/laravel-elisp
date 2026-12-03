;;; web.el --- Web routes -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-routing)
(require 'laravel-middleware)
(require 'laravel-auth)
(require 'app-handler-welcome)
(require 'app-handler-posts)
(require 'app-handler-published-posts)

(defun app-routes-web ()
  "Register web routes."
  (laravel-routes :web
    (GET "/" #'app-welcome-show :name 'welcome)
    (resources "/posts" 'app-posts :only '(index show))
    (group (:middleware '(laravel-auth-middleware))
      (POST "/posts" #'app-posts-store :name 'posts.store)
      (PUT "/posts/{post}" #'app-posts-update :name 'posts.update)
      (DELETE "/posts/{post}" #'app-posts-destroy :name 'posts.destroy)
      (POST "/posts/{post}/publish" #'app-published-posts-store :name 'posts.publish))
    (fallback (lambda (_req) (laravel-abort 404 "Page not found")))))

(provide 'app-routes-web)
;;; web.el ends here
