;;; todo.el --- Todo model with scopes and completion hooks -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-core)
(require 'laravel-db)
(require 'laravel-model)

(laravel-defmodel todo
  :table "todos"
  :scopes `((pending . ,(lambda (qb) (laravel-where qb 'completed 0)))
            (done    . ,(lambda (qb) (laravel-where qb 'completed 1))))
  :hooks (list
          :creating (lambda (attrs)
                      (let ((out (copy-sequence attrs)))
                        (unless (plist-member out :priority)
                          (setq out (plist-put out :priority "medium")))
                        (unless (plist-member out :completed)
                          (setq out (plist-put out :completed 0)))
                        out))
          :updating (lambda (attrs)
                      (let ((out (copy-sequence attrs)))
                        (when (plist-member out :completed)
                          (setq out (plist-put out :completed_at
                                               (if (member (plist-get out :completed) '(1 t))
                                                   (laravel-now-sql)
                                                 nil))))
                        out))))

(laravel-deffactory todo
  (lambda (seq)
    (list :title (format "Sample Task #%d" seq)
          :notes nil
          :priority "medium"
          :completed 0)))

(provide 'todo-model-todo)
;;; todo.el ends here
