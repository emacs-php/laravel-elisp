;;; migrations.el --- Database migrations for WebSocket chat app -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-db)

(laravel-defmigrations chat-migrations
  ("0001_01_01_000000_create_rooms_table"
   (create-table rooms
     (id)
     (string slug :unique t)
     (string name)
     (string description :nullable t)
     (timestamps)))

  ("0001_01_01_000001_create_messages_table"
   (create-table messages
     (id)
     (foreign-id room_id :references (rooms id) :cascade-on-delete t)
     (string sender)
     (text body)
     (timestamps))))

(provide 'chat-migrations)
;;; migrations.el ends here
