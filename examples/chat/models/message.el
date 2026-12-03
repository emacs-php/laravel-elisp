;;; message.el --- Chat Message model -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-model)

(laravel-defmodel message
  :table "messages"
  :relations '((belongs-to room :model room :foreign-key room_id)))

(provide 'chat-model-message)
;;; message.el ends here
