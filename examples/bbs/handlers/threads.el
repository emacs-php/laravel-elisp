;;; threads.el --- Thread view and creation handlers -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-core)
(require 'laravel-http)
(require 'laravel-middleware)
(require 'laravel-validation)
(require 'laravel-db)
(require 'laravel-model)
(require 'laravel-view)
(require 'bbs-actions)
(require 'bbs-handler-boards)

(defun bbs--render-post-item (post)
  "Render a single BBS response POST."
  (let* ((num (plist-get post :res_number))
         (name (plist-get post :name))
         (trip (plist-get post :trip))
         (email (plist-get post :email))
         (author-id (plist-get post :author_id))
         (created (plist-get post :created_at))
         (body-html (bbs-format-body-html (plist-get post :body)))
         (has-email (and email (not (string-empty-p email)))))
    (laravel-html
     (div :id (format "res-%d" num) :class "res-entry"
          (div :class "res-header"
               (span (format "%d ：" num))
               (if has-email
                   (a :href (format "mailto:%s" email) :class "res-name" name)
                 (span :class "res-name" name))
               (when trip (span :class "res-trip" (format " ◆%s" trip)))
               (span (format "：%s ID:%s" created author-id)))
          (div :class "res-body" (raw body-html))))))

(defun bbs-threads-show (req)
  "Display a thread and its responses (`?range=all|l50|1-100')."
  (let* ((board (laravel-from-route 'board 'board req))
         (thread (laravel-from-route 'thread 'thread req)))
    (unless (= (plist-get thread :board_id) (plist-get board :id))
      (laravel-abort 404 "Thread does not belong to this board"))
    (let* ((range (or (laravel-request-query-param "range" nil req) "all"))
           (all-posts (laravel-get
                       (laravel-order-by
                        (laravel-where (bbs-post-query) 'thread_id (plist-get thread :id))
                        'res_number 'asc)))
           (visible-posts (bbs-parse-range range all-posts))
           (status (laravel-session-get-flash :status nil req))
           (body-err (laravel-validation-error-for 'body req))
           (thread-url (format "/b/%s/threads/%d"
                               (plist-get board :slug)
                               (plist-get thread :id))))
      (if (laravel-request-wants-json-p req)
          (laravel-response-json
           (list :board board :thread thread :posts visible-posts))
        (laravel-response-html
         (laravel-html
          (raw "<!doctype html>")
          (html :lang "ja"
                (head
                 (meta :charset "utf-8")
                 (title (format "%s - %s" (plist-get thread :title) (plist-get board :name)))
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
                                   (button :type "submit" "書き込む")))))))))))))

(defun bbs-threads-store (req)
  "Create a new thread and response #1 on BOARD."
  (let* ((board (laravel-from-route 'board 'board req))
         (input (laravel-validate req
                  '((title :required :string (:max 120))
                    (name  :nullable :string (:max 64))
                    (email :nullable :string (:max 64))
                    (body  :required :string (:max 4000)))))
         (th (bbs-create-thread
              board
              (plist-get input :title)
              (plist-get input :name)
              (plist-get input :email)
              (plist-get input :body)
              (laravel-request-remote-addr req)))
         (url (format "/b/%s/threads/%d"
                      (plist-get board :slug)
                      (plist-get th :id))))
    (if (laravel-request-wants-json-p req)
        (laravel-response-json (list :thread th) 201)
      (laravel-session-flash :status "スレッドを立てました。" req)
      (laravel-redirect url))))

(provide 'bbs-handler-threads)
;;; threads.el ends here
