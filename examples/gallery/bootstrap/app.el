;;; app.el --- Bootstrap for image upload board sample -*- lexical-binding: t; -*-

;;; Code:

(defconst gallery-app-root-dir
  (file-name-directory
   (directory-file-name
    (file-name-directory (or load-file-name buffer-file-name))))
  "Root directory of the image gallery sample application.")

(defconst gallery-framework-lisp-dir
  (expand-file-name "../../lisp" gallery-app-root-dir)
  "Path to the laravel-elisp framework `lisp/' directory.")

(add-to-list 'load-path gallery-framework-lisp-dir)

(require 'laravel)
(require 'gallery-migrations (expand-file-name "database/migrations/migrations.el" gallery-app-root-dir))
(require 'gallery-model-image-post (expand-file-name "models/image_post.el" gallery-app-root-dir))
(require 'gallery-model-image-comment (expand-file-name "models/image_comment.el" gallery-app-root-dir))
(require 'gallery-seeders (expand-file-name "database/seeders/seeders.el" gallery-app-root-dir))
(require 'gallery-handler-posts (expand-file-name "handlers/posts.el" gallery-app-root-dir))
(require 'gallery-handler-comments (expand-file-name "handlers/comments.el" gallery-app-root-dir))
(require 'gallery-handler-likes (expand-file-name "handlers/likes.el" gallery-app-root-dir))
(require 'gallery-routes-web (expand-file-name "routes/web.el" gallery-app-root-dir))
(require 'gallery-routes-api (expand-file-name "routes/api.el" gallery-app-root-dir))

(defun gallery-app-configure (&rest extra-opts)
  "Configure and return a `laravel-app' for the image upload board sample."
  (apply #'laravel-configure
         (append
          extra-opts
          (list
           :name "Laravel-Elisp Gallery"
           :base-path gallery-app-root-dir
           :db-database (or (getenv "DB_DATABASE") "storage/database/gallery.sqlite")
           :routes (list #'gallery-routes-web #'gallery-routes-api)
           :migrations #'gallery-migrations
           :seeders #'gallery-seeders))))

(defun gallery-app-create (&rest extra-opts)
  "Create and boot the gallery application."
  (let ((app (apply #'gallery-app-configure extra-opts)))
    (setq laravel-current-app app)
    (laravel-boot app)))

(provide 'gallery-bootstrap)
;;; app.el ends here
