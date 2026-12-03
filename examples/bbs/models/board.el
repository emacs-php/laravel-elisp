;;; board.el --- Board model -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-model)

(laravel-defmodel board
  :table "boards"
  :route-key slug
  :relations '((has-many threads :model thread :foreign-key board_id)))

(provide 'bbs-model-board)
;;; board.el ends here
