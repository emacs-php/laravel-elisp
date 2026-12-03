;;; todo_completions.el --- Sub-resource handler for toggling TODO completion -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel)

(laravel-defhandler todo-completions-store (req)
  "Mark a TODO item as completed."
  (:route-models ((item todo :param todo)))
  (let ((updated (todo-update item (list :completed 1))))
    (laravel-respond-updated (list :todo updated)
                             :req req
                             :route 'todos.index
                             :flash "Completed!")))

(laravel-defhandler todo-completions-destroy (req)
  "Mark a TODO item back to active (incomplete)."
  (:route-models ((item todo :param todo)))
  (let ((updated (todo-update item (list :completed 0))))
    (laravel-respond-updated (list :todo updated)
                             :req req
                             :route 'todos.index
                             :flash "Reopened task.")))

(provide 'todo-handler-completions)
;;; todo_completions.el ends here
