;;; welcome.el --- Welcome handler -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-core)
(require 'laravel-inertia)

(defun app-welcome-show (_req)
  "Render the Welcome Inertia page."
  (laravel-inertia-render "Welcome"
                          :laravelVersion laravel-version
                          :emacsVersion emacs-version))

(provide 'app-handler-welcome)
;;; welcome.el ends here
