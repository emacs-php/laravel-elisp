;;; notify_subscribers.el --- Queued job for notifying subscribers -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-core)
(require 'laravel-async)

(laravel-defjob notify-subscribers (post-id)
  (laravel-log 'info "Notifying subscribers about post %s" post-id))

(provide 'app-job-notify-subscribers)
;;; notify_subscribers.el ends here
