;;; post_events.el --- Domain events and listeners for posts -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-core)
(require 'laravel-async)

(defun app-on-post-published (payload)
  "Handle `post-published' event PAYLOAD."
  (laravel-log 'info "Post published: id=%s" (plist-get payload :post_id)))

(defun app-register-listeners (app)
  "Register application event listeners on APP."
  (laravel-listen 'post-published #'app-on-post-published app))

(provide 'app-post-events)
;;; post_events.el ends here
