;;; seeders.el --- Database seeders -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-model)

(defun app-seed-database (_app)
  "Seed initial user and sample posts."
  (unless (laravel-exists-p (user-query))
    (let ((u (laravel-factory 'user :state '(:name "Taylor Otwell" :email "taylor@laravel.com"))))
      (laravel-factory 'post :count 3 :state (list :user_id (plist-get u :id)
                                                   :published_at (laravel-now-sql))))))

(defun app-seeders ()
  "Return list of application seeder functions."
  (list #'app-seed-database))

(provide 'app-seeders)
;;; seeders.el ends here
