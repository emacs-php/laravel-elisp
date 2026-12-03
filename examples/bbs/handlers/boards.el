;;; boards.el --- Board listing and thread-float index handlers -*- lexical-binding: t; -*-

;;; Code:

(require 'subr-x)
(require 'laravel)

(defconst bbs--css
  "body{background:#EFEFEF;color:#111;font-family:'Hiragino Kaku Gothic ProN','Meiryo',sans-serif;margin:0;padding:1rem}
.container{max-width:960px;margin:0 auto}
.box{background:#FFFFFF;border:1px solid #CCC;padding:12px 16px;margin-bottom:14px}
.board-banner{background:#CCFFCC;border:1px solid #88AA88;padding:12px 16px;margin-bottom:14px}
.thread-box{background:#EFEFEF;border:1px solid #BBB;padding:12px 16px;margin-bottom:16px}
h1,h2{margin:.2rem 0 .6rem;font-size:1.25rem}
.thread-title{color:#FF0000;font-size:1.2rem;font-weight:700}
.res-header{font-size:.9rem;margin-bottom:4px}
.res-name{color:#008000;font-weight:700}
.res-trip{color:#008000}
.res-body{margin:4px 0 14px 24px;line-height:1.55;word-break:break-word}
.anchor{color:#0000EE;text-decoration:underline}
.flash{background:#DCFCE7;border:1px solid #16A34A;color:#14532D;padding:8px 12px;margin-bottom:10px}
.err{background:#FEE2E2;border:1px solid #DC2626;color:#7F1D1D;padding:8px 12px;margin-bottom:10px}
.thread-list a{color:#0000EE;text-decoration:none}
.thread-list a:hover{text-decoration:underline}
input[type=text],textarea{border:1px solid #999;padding:5px 7px;font-size:.95rem;background:#FFF}
textarea{width:100%;box-sizing:border-box;min-height:90px}
button{padding:6px 14px;background:#DDD;border:1px solid #888;cursor:pointer;font-size:.9rem}
.nav{margin-bottom:10px;font-size:.9rem}
.nav a{color:#0000EE;margin-right:10px}"
  "Classic 2ch-style stylesheet.")

(laravel-defhandler bbs-boards-index (req)
  "Show all BBS boards on `/'."
  (let ((boards (laravel-get (laravel-order-by (board-query) 'id 'asc))))
    (laravel-respond
      :req req
      :json (list :boards boards)
      :html (laravel-html
             (raw "<!doctype html>")
             (html :lang "ja"
                   (head
                    (meta :charset "utf-8")
                    (title "Elispちゃんねる (2ch風スレッドフロート掲示板)")
                    (style (raw bbs--css)))
                   (body
                    (div :class "container"
                         (div :class "board-banner"
                              (h1 "Elispちゃんねる")
                              (p "Emacs Lisp (laravel-elisp) で動くスレッドフロート型掲示板"))
                         (div :class "box"
                              (h2 "板一覧")
                              (ul
                               (each (b boards)
                                 (laravel-let-plist (slug name (description "")) b
                                   (li
                                    (a :href (format "/b/%s" slug)
                                       (format "%s (%s)" name slug))
                                    " — "
                                    description))))))))))))

(laravel-defhandler bbs-boards-show (req)
  "Show a single board's thread-float list (`bumped_at DESC') and new thread form."
  (:route-models ((board board)))
  (let* ((q (string-trim (or (laravel-request-query-param "q" "" req) "")))
         (qb (laravel-where (thread-query) 'board_id (plist-get board :id))))
    (unless (string-empty-p q)
      (setq qb (laravel-where qb 'title 'like (format "%%%s%%" q))))
    (let ((threads (laravel-get (laravel-order-by (laravel-latest qb 'bumped_at) 'id 'desc))))
      (laravel-respond
        :req req
        :json (list :board board :threads threads)
        :html (laravel-let-plist (slug name (description "")) board
                (let ((status (laravel-session-get-flash :status nil req))
                      (title-err (laravel-validation-error-for 'title req))
                      (body-err (laravel-validation-error-for 'body req)))
                  (laravel-html
                   (raw "<!doctype html>")
                   (html :lang "ja"
                         (head
                          (meta :charset "utf-8")
                          (title (format "%s - Elispちゃんねる" name))
                          (style (raw bbs--css)))
                         (body
                          (div :class "container"
                               (div :class "nav"
                                    (a :href "/" "■ 板一覧へ戻る"))
                               (div :class "board-banner"
                                    (h1 name)
                                    (p description))
                               (when status (div :class "flash" status))
                               (when title-err (div :class "err" title-err))
                               (when body-err (div :class "err" body-err))
                               (div :class "box"
                                    (form :method "GET" :action (format "/b/%s" slug)
                                          :style "margin-bottom:10px"
                                          (input :type "text" :name "q" :value q :placeholder "スレタイ検索...")
                                          " "
                                          (button :type "submit" "検索"))
                                    (div :class "thread-list"
                                         (if (null threads)
                                             (p "スレッドがまだありません。")
                                           (let ((idx 0))
                                             (each (th threads)
                                               (progn
                                                 (setq idx (1+ idx))
                                                 (div :style "margin:4px 0"
                                                      (a :href (format "/b/%s/threads/%d"
                                                                       slug
                                                                       (plist-get th :id))
                                                         (format "%d: %s (%d)"
                                                                 idx
                                                                 (plist-get th :title)
                                                                 (plist-get th :res_count)))
                                                      (when (= (or (plist-get th :locked) 0) 1)
                                                        " [完]"))))))))
                               (div :class "box"
                                    (h2 "新規スレッド作成")
                                    (form :method "POST"
                                          :action (format "/b/%s/threads" slug)
                                          (csrf)
                                          (div :style "margin-bottom:8px"
                                               (input :type "text" :name "title"
                                                      :value (laravel-old 'title "")
                                                      :placeholder "スレッドタイトル"
                                                      :style "width:100%;box-sizing:border-box"))
                                          (div :style "margin-bottom:8px;display:flex;gap:8px;flex-wrap:wrap"
                                               (input :type "text" :name "name"
                                                      :value (laravel-old 'name "")
                                                      :placeholder "名前 (省略可 / #トリップ可)")
                                               (input :type "text" :name "email"
                                                      :value (laravel-old 'email "")
                                                      :placeholder "E-mail (sageで上げない)"))
                                          (div :style "margin-bottom:8px"
                                               (textarea :name "body" :placeholder "本文..."
                                                         (laravel-old 'body "")))
                                          (button :type "submit" "新規スレッド作成")))))))))))))

(provide 'bbs-handler-boards)
;;; boards.el ends here
