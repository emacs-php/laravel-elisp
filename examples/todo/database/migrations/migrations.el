;;; migrations.el --- Database migrations for TODO app -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-db)

(laravel-defmigrations todo-migrations
  ("0001_01_01_000000_create_todos_table"
   (create-table todos
     (id)
     (string title)
     (text notes :nullable t)
     (string priority :default "medium")
     (boolean completed :default 0)
     (timestamp completed_at :nullable t)
     (timestamps))))

(provide 'todo-migrations)
;;; migrations.el ends here
