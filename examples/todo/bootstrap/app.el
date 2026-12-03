;;; app.el --- Bootstrap for TODO sample application -*- lexical-binding: t; -*-

;;; Code:

(add-to-list 'load-path
             (expand-file-name "../../../lisp"
                               (file-name-directory (or load-file-name buffer-file-name))))

(require 'laravel)

(laravel-defapp todo
  :name "Laravel-Elisp TODO"
  :db-database "storage/database/todo.sqlite"
  :load ("database/migrations/migrations"
         "database/seeders/seeders"
         "models/todo"
         "handlers/todos"
         "handlers/todo_completions"
         "routes/web"
         "routes/api")
  :routes (list #'todo-routes-web #'todo-routes-api)
  :migrations #'todo-migrations
  :seeders #'todo-seeders)

;;; app.el ends here
