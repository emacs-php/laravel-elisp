;;; messages.el --- Chat message creation and WebSocket broadcasting -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel)

(laravel-defhandler chat-messages-store (req)
  "Persist a new chat message and broadcast it to room WebSocket subscribers."
  (:route-models ((room room))
   :validate ((sender :required :string :trim (:max 64))
              (body   :required :string :trim (:max 2000)))
   :bind (sender body))
  (let* ((slug (plist-get room :slug))
         (msg (message-create
               (list :room_id (plist-get room :id)
                     :sender sender
                     :body body))))
    (laravel-broadcast (format "chat.%s" slug) "message-created" msg)
    (laravel-respond-created (list :message msg)
                             :req req
                             :redirect (format "/rooms/%s" slug))))

(provide 'chat-handler-messages)
;;; messages.el ends here
