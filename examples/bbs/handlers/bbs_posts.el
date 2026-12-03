;;; bbs_posts.el --- Reply handler for BBS threads -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-core)
(require 'laravel-http)
(require 'laravel-middleware)
(require 'laravel-validation)
(require 'laravel-model)
(require 'bbs-actions)

(defun bbs-posts-store (req)
  "Post a reply to a BBS thread."
  (let* ((board (laravel-from-route 'board 'board req))
         (thread (laravel-from-route 'thread 'thread req)))
    (unless (= (plist-get thread :board_id) (plist-get board :id))
      (laravel-abort 404 "Thread does not belong to this board"))
    (let* ((input (laravel-validate req
                    '((name  :nullable :string (:max 64))
                      (email :nullable :string (:max 64))
                      (body  :required :string (:max 4000)))))
           (result (bbs-post-reply
                    board
                    thread
                    (plist-get input :name)
                    (plist-get input :email)
                    (plist-get input :body)
                    (laravel-request-remote-addr req)))
           (url (format "/b/%s/threads/%d#res-%d"
                        (plist-get board :slug)
                        (plist-get thread :id)
                        (plist-get result :res_number))))
      (if (laravel-request-wants-json-p req)
          (laravel-response-json result 201)
        (laravel-session-flash
         :status (if (plist-get result :sage) "書き込みました (sage)" "書き込みました")
         req)
        (laravel-redirect url)))))

(provide 'bbs-handler-posts)
;;; bbs_posts.el ends here
