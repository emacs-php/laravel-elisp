;;; bbs_posts.el --- Reply handler for BBS threads -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel)
(require 'bbs-actions)

(laravel-defhandler bbs-posts-store (req)
  "Post a reply to a BBS thread."
  (:route-models ((board board)
                  (thread thread :belongs-to (board :board_id)))
   :validate ((name  :nullable :string (:max 64))
              (email :nullable :string (:max 64))
              (body  :required :string (:max 4000)))
   :bind (name email body))
  (let* ((result (bbs-post-reply
                  board thread name email body
                  (laravel-request-remote-addr req)))
         (url (format "/b/%s/threads/%d#res-%d"
                      (plist-get board :slug)
                      (plist-get thread :id)
                      (plist-get result :res_number))))
    (laravel-respond-created
     result
     :req req
     :redirect url
     :flash (if (plist-get result :sage) "書き込みました (sage)" "書き込みました"))))

(provide 'bbs-handler-posts)
;;; bbs_posts.el ends here
