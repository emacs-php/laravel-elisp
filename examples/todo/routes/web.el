;;; web.el --- Web routes for TODO app -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-routing)
(require 'todo-handler-todos)
(require 'todo-handler-completions)

(defun todo-routes-web ()
  "Register web routes for the TODO application."
  (laravel-routes :web
    (GET "/" #'todo-todos-index :name 'home)
    (resources "/todos" 'todo-todos :only '(index show store update destroy))
    (PUT "/todos/{todo}/complete" #'todo-completions-store :name 'todos.complete)
    (DELETE "/todos/{todo}/complete" #'todo-completions-destroy :name 'todos.reopen)))

(provide 'todo-routes-web)
;;; web.el ends here
