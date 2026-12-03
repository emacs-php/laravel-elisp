;;; todo_completions.el --- Sub-resource handler for toggling TODO completion -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-core)
(require 'laravel-http)
(require 'laravel-middleware)
(require 'laravel-model)
(require 'laravel-routing)

(defun todo-completions-store (req)
  "Mark a TODO item as completed."
  (let* ((item (laravel-from-route 'todo 'todo req))
         (updated (todo-update item (list :completed 1))))
    (if (laravel-request-wants-json-p req)
        (laravel-response-json (list :todo updated))
      (laravel-session-flash :status "Completed!" req)
      (laravel-redirect-route 'todos.index))))

(defun todo-completions-destroy (req)
  "Mark a TODO item back to active (incomplete)."
  (let* ((item (laravel-from-route 'todo 'todo req))
         (updated (todo-update item (list :completed 0))))
    (if (laravel-request-wants-json-p req)
        (laravel-response-json (list :todo updated))
      (laravel-session-flash :status "Reopened task." req)
      (laravel-redirect-route 'todos.index))))

(provide 'todo-handler-completions)
;;; todo_completions.el ends here
