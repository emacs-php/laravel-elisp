;;; migrations.el --- Database migrations for WebSocket chat app -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-db)

(defun chat-migrations ()
  "Return ordered migrations for the chat application."
  (list
   (laravel-migration-entry
    "0001_01_01_000000_create_rooms_table"
    (lambda ()
      (laravel-schema-create 'rooms
        (lambda (table)
          (laravel-bp-id table)
          (laravel-bp-string table 'slug :unique t)
          (laravel-bp-string table 'name)
          (laravel-bp-string table 'description :nullable t)
          (laravel-bp-timestamps table))))
    (lambda ()
      (laravel-schema-drop-if-exists 'rooms)))

   (laravel-migration-entry
    "0001_01_01_000001_create_messages_table"
    (lambda ()
      (laravel-schema-create 'messages
        (lambda (table)
          (laravel-bp-id table)
          (laravel-bp-foreign-id table 'room_id)
          (laravel-bp-string table 'sender)
          (laravel-bp-text table 'body)
          (laravel-bp-timestamps table))))
    (lambda ()
      (laravel-schema-drop-if-exists 'messages)))))

(provide 'chat-migrations)
;;; migrations.el ends here
