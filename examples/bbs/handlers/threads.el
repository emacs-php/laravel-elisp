;;; threads.el --- Thread view and creation handlers -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel)
(require 'bbs-actions)
(require 'bbs-handler-boards)

(defun bbs--render-post-item (post)
  "Render a single BBS response POST."
  (laravel-let-plist (res-number name trip email author-id created-at body) post
    (let ((body-html (bbs-format-body-html body)))
      (laravel-html
       (div :id (format "res-%d" res-number) :class "res-entry"
            (div :class "res-header"
                 (span (format "%d ：" res-number))
                 (if (laravel-non-blank email)
                     (a :href (format "mailto:%s" email) :class "res-name" name)
                   (span :class "res-name" name))
                 (when trip (span :class "res-trip" (format " ◆%s" trip)))
                 (span (format "：%s ID:%s" created-at author-id)))
            (div :class "res-body" (raw body-html)))))))

(laravel-defhandler bbs-threads-show (req)
  "Display a thread and its responses (`?range=all|l50|1-100')."
  (:route-models ((board board)
                  (thread thread :belongs-to (board :board_id))))
  (let* ((range (or (laravel-request-query-param "range" nil req) "all"))
         (all-posts (laravel-get
                     (laravel-order-by
                      (laravel-where (bbs-post-query) 'thread_id (plist-get thread :id))
                      'res_number 'asc)))
         (visible-posts (bbs-parse-range range all-posts)))
    (laravel-respond
      :req req
      :json (list :board board :thread thread :posts visible-posts)
      :html (let ((status (laravel-session-get-flash :status nil req))
                  (body-err (laravel-validation-error-for 'body req))
                  (thread-url (format "/b/%s/threads/%d"
                                      (plist-get board :slug)
                                      (plist-get thread :id))))
              (laravel-html
               (raw "<!doctype html>")
               (html :lang "ja"
                     (head
                      (meta :charset "utf-8")
                      (title (format "%s - %s"
                                     (plist-get thread :title)
                                     (plist-get board :name)))
                      (style (raw bbs--css)))
                     (body
                      (div :class "container"
                           (div :class "nav"
                                (a :href (format "/b/%s" (plist-get board :slug))
                                   (format "■ %s へ戻る" (plist-get board :name)))
                                (a :href thread-url "全部")
                                (a :href (concat thread-url "?range=l50") "最新50")
                                (a :href (concat thread-url "?range=1-100") "1-100"))
                           (when status (div :class "flash" status))
                           (when body-err (div :class "err" body-err))
                           (div :class "thread-box"
                                (div :class "thread-title" (plist-get thread :title))
                                (p :style "font-size:.85rem;color:#555"
                                   (format "レス数: %d" (plist-get thread :res_count)))
                                (each (p visible-posts)
                                  (raw (bbs--render-post-item p))))
                           (div :class "box"
                                (if (>= (or (plist-get thread :res_count) 0) bbs-max-responses)
                                    (p :class "err"
                                       "このスレッドは1000を超えました。新しいスレッドを立ててください。")
                                  (form :method "POST"
                                        :action (concat thread-url "/posts")
                                        (csrf)
                                        (div :style "margin-bottom:8px;display:flex;gap:8px;flex-wrap:wrap"
                                             (input :type "text" :name "name"
                                                    :value (laravel-old 'name "")
                                                    :placeholder "名前 (省略可 / #トリップ可)")
                                             (input :type "text" :name "email"
                                                    :value (laravel-old 'email "")
                                                    :placeholder "E-mail (sageで上げない)"))
                                        (div :style "margin-bottom:8px"
                                             (textarea :name "body" :placeholder "書き込み内容..."
                                                       (laravel-old 'body "")))
                                        (button :type "submit" "書き込む"))))))))))))

(laravel-defhandler bbs-threads-store (req)
  "Create a new thread and response #1 on BOARD."
  (:route-models ((board board))
   :validate ((title :required :string (:max 120))
              (name  :nullable :string (:max 64))
              (email :nullable :string (:max 64))
              (body  :required :string (:max 4000)))
   :bind (title name email body))
  (let* ((th (bbs-create-thread
              board title name email body
              (laravel-request-remote-addr req)))
         (url (format "/b/%s/threads/%d"
                      (plist-get board :slug)
                      (plist-get th :id))))
    (laravel-respond-created (list :thread th)
                             :req req
                             :redirect url
                             :flash "スレッドを立てました。")))

(provide 'bbs-handler-threads)
;;; threads.el ends here
