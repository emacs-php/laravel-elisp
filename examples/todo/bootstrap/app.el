;;; app.el --- Bootstrap for TODO sample application -*- lexical-binding: t; -*-

;;; Code:

(defconst todo-app-root-dir
  (file-name-directory
   (directory-file-name
    (file-name-directory (or load-file-name buffer-file-name))))
  "Root directory of the TODO sample application.")

(defconst todo-framework-lisp-dir
  (expand-file-name "../../lisp" todo-app-root-dir)
  "Path to the laravel-elisp framework `lisp/' directory.")

(add-to-list 'load-path todo-framework-lisp-dir)

(require 'laravel)
(require 'todo-migrations (expand-file-name "database/migrations/migrations.el" todo-app-root-dir))
(require 'todo-seeders (expand-file-name "database/seeders/seeders.el" todo-app-root-dir))
(require 'todo-model-todo (expand-file-name "models/todo.el" todo-app-root-dir))
(require 'todo-handler-todos (expand-file-name "handlers/todos.el" todo-app-root-dir))
(require 'todo-handler-completions (expand-file-name "handlers/todo_completions.el" todo-app-root-dir))
(require 'todo-routes-web (expand-file-name "routes/web.el" todo-app-root-dir))
(require 'todo-routes-api (expand-file-name "routes/api.el" todo-app-root-dir))

(defun todo-app-configure (&rest extra-opts)
  "Configure and return a `laravel-app' for the TODO sample."
  (apply #'laravel-configure
         (append
          extra-opts
          (list
           :name "Laravel-Elisp TODO"
           :base-path todo-app-root-dir
           :db-database (or (getenv "DB_DATABASE") "storage/database/todo.sqlite")
           :routes (list #'todo-routes-web #'todo-routes-api)
           :migrations #'todo-migrations
           :seeders #'todo-seeders))))

(defun todo-app-create (&rest extra-opts)
  "Create and boot the TODO application."
  (let ((app (apply #'todo-app-configure extra-opts)))
    (setq laravel-current-app app)
    (laravel-boot app)))

(provide 'todo-bootstrap)
;;; app.el ends here
