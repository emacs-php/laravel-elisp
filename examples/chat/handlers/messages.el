;;; messages.el --- Chat message creation and WebSocket broadcasting -*- lexical-binding: t; -*-

;;; Code:

(require 'subr-x)
(require 'laravel-core)
(require 'laravel-http)
(require 'laravel-validation)
(require 'laravel-model)
(require 'laravel-broadcast)

(defun chat-messages-store (req)
  "Persist a new chat message and broadcast it to room WebSocket subscribers."
  (let* ((room (laravel-from-route 'room 'room req))
         (input (laravel-validate req
                  '((sender :required :string (:max 64))
                    (body   :required :string (:max 2000)))))
         (msg (message-create
               (list :room_id (plist-get room :id)
                     :sender (string-trim (plist-get input :sender))
                     :body (string-trim (plist-get input :body)))))
         (channel (format "chat.%s" (plist-get room :slug))))
    (laravel-broadcast channel "message-created" msg)
    (if (laravel-request-wants-json-p req)
        (laravel-response-json (list :message msg) 201)
      (laravel-redirect (format "/rooms/%s" (plist-get room :slug))))))

(provide 'chat-handler-messages)
;;; messages.el ends here
