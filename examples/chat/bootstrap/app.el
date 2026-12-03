;;; app.el --- Bootstrap for WebSocket chat sample application -*- lexical-binding: t; -*-

;;; Code:

(defconst chat-app-root-dir
  (file-name-directory
   (directory-file-name
    (file-name-directory (or load-file-name buffer-file-name))))
  "Root directory of the chat sample application.")

(defconst chat-framework-lisp-dir
  (expand-file-name "../../lisp" chat-app-root-dir)
  "Path to the laravel-elisp framework `lisp/' directory.")

(add-to-list 'load-path chat-framework-lisp-dir)

(require 'laravel)
(require 'chat-migrations (expand-file-name "database/migrations/migrations.el" chat-app-root-dir))
(require 'chat-model-room (expand-file-name "models/room.el" chat-app-root-dir))
(require 'chat-model-message (expand-file-name "models/message.el" chat-app-root-dir))
(require 'chat-seeders (expand-file-name "database/seeders/seeders.el" chat-app-root-dir))
(require 'chat-routes-channels (expand-file-name "routes/channels.el" chat-app-root-dir))
(require 'chat-handler-rooms (expand-file-name "handlers/rooms.el" chat-app-root-dir))
(require 'chat-handler-messages (expand-file-name "handlers/messages.el" chat-app-root-dir))
(require 'chat-routes-web (expand-file-name "routes/web.el" chat-app-root-dir))
(require 'chat-routes-api (expand-file-name "routes/api.el" chat-app-root-dir))

(defun chat-app-configure (&rest extra-opts)
  "Configure and return a `laravel-app' for the WebSocket chat sample."
  (apply #'laravel-configure
         (append
          extra-opts
          (list
           :name "Laravel-Elisp Chat"
           :base-path chat-app-root-dir
           :db-database (or (getenv "DB_DATABASE") "storage/database/chat.sqlite")
           :routes (list #'chat-routes-web #'chat-routes-api)
           :channels (list #'chat-routes-channels)
           :migrations #'chat-migrations
           :seeders #'chat-seeders))))

(defun chat-app-create (&rest extra-opts)
  "Create and boot the chat application."
  (let ((app (apply #'chat-app-configure extra-opts)))
    (setq laravel-current-app app)
    (laravel-boot app)))

(provide 'chat-bootstrap)
;;; app.el ends here
