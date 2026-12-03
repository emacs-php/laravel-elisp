;;; inspire.el --- Inspire Artisan command -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-console)

(defconst app-inspiring-quotes
  '("Simplicity is the ultimate sophistication. — Leonardo da Vinci"
    "Code is data, and data is code. — John McCarthy"
    "An Emacs Lisp developer builds the workbench while building the house."
    "Simplicity is about subtracting the obvious and adding the meaningful. — John Maeda")
  "Collection of inspiring quotes.")

(laravel-defcommand "inspire" "Display an inspiring quote" ()
  (let ((q (nth (random (length app-inspiring-quotes)) app-inspiring-quotes)))
    (laravel-console-line "%s" q)))

(provide 'app-command-inspire)
;;; inspire.el ends here
