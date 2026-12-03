;;; api.el --- API routes for WebSocket chat app -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-routing)
(require 'chat-handler-rooms)
(require 'chat-handler-messages)

(defun chat-routes-api ()
  "Register stateless JSON API routes for the chat application."
  (laravel-routes :api
    (GET "/rooms" #'chat-rooms-index :name 'api.rooms.index)
    (GET "/rooms/{room}" #'chat-rooms-show :name 'api.rooms.show)
    (POST "/rooms/{room}/messages" #'chat-messages-store :name 'api.messages.store)))

(provide 'chat-routes-api)
;;; api.el ends here
