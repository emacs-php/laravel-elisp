;;; web.el --- Web routes -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-routing)
(require 'laravel-middleware)
(require 'laravel-auth)
(require 'app-handler-welcome)
(require 'app-handler-auth)
(require 'app-handler-posts)
(require 'app-handler-published-posts)

(defun app-routes-web ()
  "Register web routes."
  (laravel-routes :web
    (GET "/" #'app-welcome-show :name 'welcome)
    (group (:middleware '(laravel-guest-middleware))
      (POST "/register" #'app-auth-register :name 'register)
      (POST "/login" #'app-auth-login :name 'login))
    (resources "/posts" 'app-posts :only '(index show))
    (group (:middleware '(laravel-auth-middleware))
      (GET "/me" #'app-auth-me :name 'auth.me)
      (POST "/logout" #'app-auth-logout :name 'logout)
      (POST "/posts" #'app-posts-store :name 'posts.store)
      (PUT "/posts/{post}" #'app-posts-update :name 'posts.update)
      (DELETE "/posts/{post}" #'app-posts-destroy :name 'posts.destroy)
      (POST "/posts/{post}/publish" #'app-published-posts-store :name 'posts.publish))
    (fallback (lambda (_req) (laravel-abort 404 "Page not found")))))

(provide 'app-routes-web)
;;; web.el ends here
