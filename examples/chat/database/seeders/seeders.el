;;; seeders.el --- Seed default chat rooms -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-db)
(require 'laravel-model)

(defun chat-seed-rooms (_app)
  "Seed initial chat rooms and welcome message."
  (unless (laravel-exists-p (room-query))
    (let ((lobby (room-create '(:slug "lobby"
                                :name "雑談ロビー"
                                :description "誰でも参加できるリアルタイムチャット")))
          (_emacs (room-create '(:slug "emacs"
                                 :name "Emacs開発部屋"
                                 :description "Elisp と laravel-elisp の話題"))))
      (message-create
       (list :room_id (plist-get lobby :id)
             :sender "System"
             :body "Welcome to Laravel-Elisp WebSocket Chat!")))))

(defun chat-seeders ()
  "Return list of chat application seeders."
  (list #'chat-seed-rooms))

(provide 'chat-seeders)
;;; seeders.el ends here
