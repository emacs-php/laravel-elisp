;;; app.el --- Bootstrap for image upload board sample -*- lexical-binding: t; -*-

;;; Code:

(add-to-list 'load-path
             (expand-file-name "../../../lisp"
                               (file-name-directory (or load-file-name buffer-file-name))))

(require 'laravel)

(laravel-defapp gallery
  :name "Laravel-Elisp Gallery"
  :db-database "storage/database/gallery.sqlite"
  :load ("database/migrations/migrations"
         "models/image_post"
         "models/image_comment"
         "database/seeders/seeders"
         "handlers/posts"
         "handlers/comments"
         "handlers/likes"
         "routes/web"
         "routes/api")
  :routes (list #'gallery-routes-web #'gallery-routes-api)
  :migrations #'gallery-migrations
  :seeders #'gallery-seeders)

;;; app.el ends here
