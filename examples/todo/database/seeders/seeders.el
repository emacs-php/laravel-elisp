;;; seeders.el --- Seed initial TODO items -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-db)
(require 'laravel-model)

(defun todo-seed-sample (_app)
  "Seed initial TODO items if table is empty."
  (unless (laravel-exists-p (todo-query))
    (todo-create '(:title "Design laravel-elisp architecture"
                   :notes "Check Go and Rust ports for inspiration"
                   :priority "high"
                   :completed 1))
    (todo-create '(:title "Write TODO sample with S-expression HTML"
                   :notes "Verify CSRF, method spoofing, and flash errors"
                   :priority "high"
                   :completed 0))
    (todo-create '(:title "Explore 2ch-style thread-float BBS"
                   :notes "Implement age/sage, >>anchor, and daily ID"
                   :priority "medium"
                   :completed 0))))

(defun todo-seeders ()
  "Return list of TODO application seeders."
  (list #'todo-seed-sample))

(provide 'todo-seeders)
;;; seeders.el ends here
