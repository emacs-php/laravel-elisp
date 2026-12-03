;;; app.el --- Application bootstrap and configuration -*- lexical-binding: t; -*-

;;; Commentary:

;; Mirrors `bootstrap/app.go' and `src/app.rs': configures routes,
;; middleware, migrations, seeders, models, policies, events, jobs,
;; commands, and shared Inertia props for the application.

;;; Code:

(defconst app-root-dir
  (file-name-directory
   (directory-file-name
    (file-name-directory (or load-file-name buffer-file-name))))
  "Root directory of the application.")

(add-to-list 'load-path (expand-file-name "lisp" app-root-dir))

(require 'laravel)
(require 'app-migrations (expand-file-name "database/migrations/migrations.el" app-root-dir))
(require 'app-seeders (expand-file-name "database/seeders/seeders.el" app-root-dir))
(require 'app-model-user (expand-file-name "models/user.el" app-root-dir))
(require 'app-model-post (expand-file-name "models/post.el" app-root-dir))
(require 'app-post-events (expand-file-name "events/post_events.el" app-root-dir))
(require 'app-job-notify-subscribers (expand-file-name "jobs/notify_subscribers.el" app-root-dir))
(require 'app-handler-welcome (expand-file-name "handlers/welcome.el" app-root-dir))
(require 'app-handler-auth (expand-file-name "handlers/auth.el" app-root-dir))
(require 'app-handler-posts (expand-file-name "handlers/posts.el" app-root-dir))
(require 'app-handler-published-posts (expand-file-name "handlers/published_posts.el" app-root-dir))
(require 'app-routes-web (expand-file-name "routes/web.el" app-root-dir))
(require 'app-routes-api (expand-file-name "routes/api.el" app-root-dir))
(require 'app-command-inspire (expand-file-name "commands/inspire.el" app-root-dir))

(defun app-share-inertia-props (req)
  "Share global props with every Inertia response for REQ."
  (list :name (laravel-config 'app.name)
        :status (and req (laravel-session-get-flash :status nil req))))

(defun app-configure (&rest extra-opts)
  "Configure and return a `laravel-app' instance with optional EXTRA-OPTS."
  (apply #'laravel-configure
         (append
          extra-opts
          (list
           :base-path app-root-dir
           :routes (list #'app-routes-web #'app-routes-api)
           :migrations #'app-migrations
           :seeders #'app-seeders
           :listeners #'app-register-listeners
           :inertia-share #'app-share-inertia-props
           :boot (lambda (app)
                   (app-register-post-policies app))))))

(defun app-create (&rest extra-opts)
  "Create and boot the Laravel-Elisp application."
  (let ((app (apply #'app-configure extra-opts)))
    (setq laravel-current-app app)
    (laravel-boot app)))

(provide 'app-bootstrap)
;;; app.el ends here
