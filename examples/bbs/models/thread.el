;;; thread.el --- Thread model -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-model)

(laravel-defmodel thread
  :table "threads"
  :relations '((belongs-to board :model board :foreign-key board_id)
               (has-many posts :model bbs-post :foreign-key thread_id)))

(provide 'bbs-model-thread)
;;; thread.el ends here
