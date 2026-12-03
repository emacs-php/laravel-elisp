;;; api.el --- API routes for TODO app -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-routing)
(require 'todo-handler-todos)
(require 'todo-handler-completions)

(defun todo-routes-api ()
  "Register stateless JSON API routes for the TODO application."
  (laravel-routes :api
    (resources "/todos" 'todo-todos :only '(index show store update destroy) :name "api.todos")
    (PUT "/todos/{todo}/complete" #'todo-completions-store :name 'api.todos.complete)
    (DELETE "/todos/{todo}/complete" #'todo-completions-destroy :name 'api.todos.reopen)))

(provide 'todo-routes-api)
;;; api.el ends here
