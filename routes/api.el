;;; api.el --- Stateless API routes -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-core)
(require 'laravel-http)
(require 'laravel-routing)
(require 'app-handler-posts)

(defun app-routes-api ()
  "Register API routes under `/api'."
  (laravel-routes :api
    (GET "/version"
         (lambda (_req)
           (laravel-response-json (list :laravel laravel-version :emacs emacs-version)))
         :name 'api.version)
    (GET "/posts" #'app-posts-index :name 'api.posts.index)
    (GET "/posts/{post}" #'app-posts-show :name 'api.posts.show)
    (fallback (lambda (_req) (laravel-abort 404 "API endpoint not found")))))

(provide 'app-routes-api)
;;; api.el ends here
