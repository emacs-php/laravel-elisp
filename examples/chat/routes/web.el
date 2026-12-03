;;; web.el --- Web routes for WebSocket chat app -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-routing)
(require 'chat-handler-rooms)
(require 'chat-handler-messages)

(defun chat-routes-web ()
  "Register web routes for the chat application."
  (laravel-routes :web
    (GET "/" #'chat-rooms-index :name 'rooms.index)
    (GET "/rooms/{room}" #'chat-rooms-show :name 'rooms.show)
    (POST "/rooms/{room}/messages" #'chat-messages-store :name 'messages.store)))

(provide 'chat-routes-web)
;;; web.el ends here
