;;; user.el --- User model and factory -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-core)
(require 'laravel-crypt)
(require 'laravel-model)

(laravel-defmodel user
  :table "users"
  :hidden '(password remember_token)
  :relations '((has-many posts :model post :foreign-key user_id)))

(laravel-deffactory user
  (lambda (seq)
    (list :name (format "User %d" seq)
          :email (format "user%d@example.com" seq)
          :email_verified_at (laravel-now-sql)
          :password (laravel-hash-make "password"))))

(provide 'app-model-user)
;;; user.el ends here
