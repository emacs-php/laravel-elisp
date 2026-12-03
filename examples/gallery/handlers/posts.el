;;; posts.el --- Resource handler for image gallery posts -*- lexical-binding: t; -*-

;;; Code:

(require 'subr-x)
(require 'laravel-core)
(require 'laravel-http)
(require 'laravel-middleware)
(require 'laravel-validation)
(require 'laravel-db)
(require 'laravel-model)
(require 'laravel-routing)
(require 'laravel-storage)
(require 'laravel-view)

(defconst gallery--css
  "body{font-family:system-ui,-apple-system,sans-serif;max-width:960px;margin:2rem auto;padding:0 1rem;background:#f8fafc;color:#0f172a}
.card{background:#fff;border:1px solid #e2e8f0;border-radius:10px;padding:1rem 1.25rem;margin-bottom:1.25rem;box-shadow:0 1px 2px rgba(0,0,0,.04)}
.grid{display:grid;grid-template-columns:repeat(auto-fill,minmax(260px,1fr));gap:1rem}
.thumb{width:100%;height:180px;object-fit:cover;border-radius:8px;background:#e2e8f0;display:block;margin-bottom:.6rem}
.full-img{max-width:100%;border-radius:8px;border:1px solid #e2e8f0;display:block;margin:.75rem 0}
.row{display:flex;gap:.5rem;align-items:center;flex-wrap:wrap;margin-bottom:.65rem}
input[type=text],textarea{padding:.5rem .65rem;border:1px solid #cbd5e1;border-radius:6px;font-size:.95rem}
textarea{width:100%;box-sizing:border-box;min-height:70px}
button{padding:.5rem .9rem;border:0;border-radius:6px;background:#2563eb;color:#fff;cursor:pointer}
button.danger{background:#dc2626}
.flash{padding:.6rem .9rem;border-radius:6px;background:#dcfce7;color:#166534;margin-bottom:1rem}
.err{padding:.6rem .9rem;border-radius:6px;background:#fee2e2;color:#991b1b;margin-bottom:1rem}
.meta{font-size:.82rem;color:#64748b}"
  "Embedded CSS for the image upload board.")

(defun gallery--render-index (posts q)
  "Render the gallery index page with upload form for POSTS and search Q."
  (let ((status (laravel-session-get-flash :status))
        (title-err (laravel-validation-error-for 'title))
        (image-err (laravel-validation-error-for 'image)))
    (laravel-html
     (raw "<!doctype html>")
     (html :lang "ja"
           (head
            (meta :charset "utf-8")
            (meta :name "viewport" :content "width=device-width, initial-scale=1")
            (title "Laravel-Elisp 画像アップロード掲示板")
            (style (raw gallery--css)))
           (body
            (h1 "Laravel-Elisp 画像アップロード掲示板")
            (when status (div :class "flash" status))
            (when title-err (div :class "err" title-err))
            (when image-err (div :class "err" image-err))
            (div :class "card"
                 (h2 :style "margin-top:0" "画像を投稿する")
                 (form :method "POST" :action "/posts" :enctype "multipart/form-data"
                       (csrf)
                       (div :class "row"
                            (input :type "text" :name "title"
                                   :value (laravel-old 'title "")
                                   :placeholder "タイトル (必須)" :style "flex:1")
                            (input :type "text" :name "author"
                                   :value (laravel-old 'author "")
                                   :placeholder "投稿者名 (省略可)"))
                       (div :class "row"
                            (input :type "file" :name "image"
                                   :accept "image/png,image/jpeg,image/gif,image/webp,image/svg+xml"))
                       (div :style "margin-bottom:.65rem"
                            (textarea :name "caption" :placeholder "コメント・説明..."
                                      (laravel-old 'caption "")))
                       (button :type "submit" "アップロード")))
            (div :class "row" :style "justify-content:space-between"
                 (h2 :style "margin:0" (format "投稿一覧 (%d件)" (length posts)))
                 (form :method "GET" :action "/" :class "row" :style "margin:0"
                       (input :type "text" :name "q" :value (or q "") :placeholder "タイトル検索...")
                       (button :type "submit" "検索")))
            (div :class "grid"
                 (each (p posts)
                   (let* ((id (plist-get p :id))
                          (url (laravel-storage-url (plist-get p :image_path))))
                     (div :class "card"
                          (a :href (format "/posts/%d" id)
                             (img :class "thumb" :src url :alt (plist-get p :title)))
                          (h3 :style "margin:.2rem 0"
                              (a :href (format "/posts/%d" id) (plist-get p :title)))
                          (div :class "meta"
                               (format "%s ・ %d bytes ・ ♥ %d"
                                       (plist-get p :author)
                                       (plist-get p :file_size)
                                       (or (plist-get p :likes) 0))))))))))))

(defun gallery--render-show (post comments)
  "Render image detail page for POST and COMMENTS."
  (let ((id (plist-get post :id))
        (img-url (laravel-storage-url (plist-get post :image_path)))
        (status (laravel-session-get-flash :status))
        (body-err (laravel-validation-error-for 'body)))
    (laravel-html
     (raw "<!doctype html>")
     (html :lang "ja"
           (head
            (meta :charset "utf-8")
            (title (format "%s - 画像掲示板" (plist-get post :title)))
            (style (raw gallery--css)))
           (body
            (p (a :href "/" "← 一覧へ戻る"))
            (when status (div :class "flash" status))
            (when body-err (div :class "err" body-err))
            (div :class "card"
                 (h1 :style "margin-top:0" (plist-get post :title))
                 (div :class "meta"
                      (format "投稿者: %s | ファイル: %s (%s, %d bytes)"
                              (plist-get post :author)
                              (plist-get post :original_name)
                              (plist-get post :mime_type)
                              (plist-get post :file_size)))
                 (img :class "full-img" :src img-url :alt (plist-get post :title))
                 (when-let* ((cap (plist-get post :caption)))
                   (unless (string-empty-p cap)
                     (p cap)))
                 (div :class "row"
                      (form :method "POST" :action (format "/posts/%d/like" id) :style "margin:0"
                            (csrf)
                            (button :type "submit"
                                    (format "♥ いいね (%d)" (or (plist-get post :likes) 0))))
                      (form :method "POST" :action (format "/posts/%d" id) :style "margin:0"
                            (csrf)
                            (method "DELETE")
                            (button :type "submit" :class "danger" "削除"))))
            (div :class "card"
                 (h2 :style "margin-top:0" (format "コメント (%d)" (length comments)))
                 (each (c comments)
                   (div :style "border-bottom:1px solid #f1f5f9;padding:.4rem 0"
                        (strong (plist-get c :author)) ": " (plist-get c :body)))
                 (form :method "POST" :action (format "/posts/%d/comments" id) :style "margin-top:.75rem"
                       (csrf)
                       (div :class "row"
                            (input :type "text" :name "author" :placeholder "名前 (省略可)")
                            (input :type "text" :name "body" :placeholder "コメント..." :style "flex:1")
                            (button :type "submit" "投稿")))))))))

(defun gallery-posts-index (req)
  "List uploaded images with optional `?q=' title filter."
  (let* ((q (string-trim (or (laravel-request-query-param "q" "" req) "")))
         (qb (image-post-query)))
    (unless (string-empty-p q)
      (setq qb (laravel-where qb 'title 'like (format "%%%s%%" q))))
    (let ((posts (laravel-get (laravel-order-by (laravel-latest qb 'created_at) 'id 'desc))))
      (if (laravel-request-wants-json-p req)
          (laravel-response-json
           (list :posts
                 (mapcar (lambda (p)
                           (plist-put (copy-sequence p)
                                      :image_url (laravel-storage-url (plist-get p :image_path))))
                         posts)))
        (laravel-response-html (gallery--render-index posts q))))))

(defun gallery-posts-show (req)
  "Display a single uploaded image post and its comments."
  (let* ((post (laravel-from-route 'image-post 'post req))
         (comments (laravel-get
                    (laravel-order-by
                     (laravel-where (image-comment-query) 'image_post_id (plist-get post :id))
                     'id 'asc))))
    (if (laravel-request-wants-json-p req)
        (laravel-response-json
         (list :post (plist-put (copy-sequence post)
                                :image_url (laravel-storage-url (plist-get post :image_path)))
               :comments comments))
      (laravel-response-html (gallery--render-show post comments)))))

(defun gallery-posts-store (req)
  "Validate multipart form + image file, store on public disk, and save DB row."
  (let* ((input (laravel-validate req
                  '((title   :required :string (:max 120))
                    (author  :nullable :string (:max 64))
                    (caption :nullable :string (:max 1000))
                    (image   :required :image (:mimes "png" "jpg" "jpeg" "gif" "webp" "svg")
                             (:max-kb 2048)))))
         (file (plist-get input :image))
         (stored-rel (laravel-storage-store-uploaded file "uploads" 'public))
         (author (let ((a (string-trim (or (plist-get input :author) ""))))
                   (if (string-empty-p a) "Anonymous" a)))
         (post (image-post-create
                (list :title (string-trim (plist-get input :title))
                      :author author
                      :caption (plist-get input :caption)
                      :image_path stored-rel
                      :original_name (laravel-uploaded-file-filename file)
                      :mime_type (laravel-uploaded-file-mime-type file)
                      :file_size (laravel-uploaded-file-size file)
                      :likes 0))))
    (if (laravel-request-wants-json-p req)
        (laravel-response-json
         (list :post (plist-put (copy-sequence post)
                                :image_url (laravel-storage-url stored-rel)))
         201)
      (laravel-session-flash :status "画像をアップロードしました！" req)
      (laravel-redirect (format "/posts/%d" (plist-get post :id))))))

(defun gallery-posts-destroy (req)
  "Delete image post and remove its stored file from disk."
  (let ((post (laravel-from-route 'image-post 'post req)))
    (laravel-storage-delete (plist-get post :image_path) 'public)
    (image-post-delete post)
    (if (laravel-request-wants-json-p req)
        (laravel-make-response :status 204 :body "")
      (laravel-session-flash :status "投稿と画像ファイルを削除しました。" req)
      (laravel-redirect "/"))))

(provide 'gallery-handler-posts)
;;; posts.el ends here
