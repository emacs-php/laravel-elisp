;;; app.el --- Bootstrap for WebSocket chat sample application -*- lexical-binding: t; -*-

;;; Code:

(add-to-list 'load-path
             (expand-file-name "../../../lisp"
                               (file-name-directory (or load-file-name buffer-file-name))))

(require 'laravel)

(laravel-defapp chat
  :name "Laravel-Elisp Chat"
  :db-database "storage/database/chat.sqlite"
  :load ("database/migrations/migrations"
         "models/room"
         "models/message"
         "database/seeders/seeders"
         "routes/channels"
         "handlers/rooms"
         "handlers/messages"
         "routes/web"
         "routes/api")
  :routes (list #'chat-routes-web #'chat-routes-api)
  :channels (list #'chat-routes-channels)
  :migrations #'chat-migrations
  :seeders #'chat-seeders)

;;; app.el ends here
