;;; channels.el --- Broadcast channel authorization -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-broadcast)

(defun chat-routes-channels ()
  "Register public and presence channels for chat rooms."
  (laravel-channels
    (public "chat.{room}")
    (presence "presence.chat.{room}"
              (lambda (user _params data)
                (let ((nick (or (and user (plist-get user :name))
                                (and (listp data) (plist-get data :name))
                                "Guest")))
                  (list :name nick))))))

(provide 'chat-routes-channels)
;;; channels.el ends here
