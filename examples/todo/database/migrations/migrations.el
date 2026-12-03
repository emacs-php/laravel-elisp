;;; migrations.el --- Database migrations for TODO app -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-db)

(defun todo-migrations ()
  "Return ordered migrations for the TODO application."
  (list
   (laravel-migration-entry
    "0001_01_01_000000_create_todos_table"
    (lambda ()
      (laravel-schema-create 'todos
        (lambda (table)
          (laravel-bp-id table)
          (laravel-bp-string table 'title)
          (laravel-bp-text table 'notes :nullable t)
          (laravel-bp-string table 'priority :default "medium")
          (laravel-bp-boolean table 'completed :default 0)
          (laravel-bp-timestamp table 'completed_at :nullable t)
          (laravel-bp-timestamps table))))
    (lambda ()
      (laravel-schema-drop-if-exists 'todos)))))

(provide 'todo-migrations)
;;; migrations.el ends here
