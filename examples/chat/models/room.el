;;; room.el --- Chat Room model -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-model)

(laravel-defmodel room
  :table "rooms"
  :route-key slug
  :relations '((has-many messages :model message :foreign-key room_id)))

(provide 'chat-model-room)
;;; room.el ends here
