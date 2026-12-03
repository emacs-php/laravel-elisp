;;; bbs-test.el --- Feature tests for 2ch-style thread-float BBS -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'url-util)

(let* ((this-dir (file-name-directory (or load-file-name buffer-file-name)))
       (app-dir (file-name-directory (directory-file-name this-dir)))
       (fw-lisp (expand-file-name "../../lisp" app-dir)))
  (add-to-list 'load-path fw-lisp)
  (load (expand-file-name "bootstrap/app.el" app-dir) nil t))

(require 'laravel-test)

(defun bbs-test-app ()
  "Create an isolated in-memory BBS app for testing."
  (bbs-app-configure
   :env "testing"
   :key "base64:dGVzdC1zZWNyZXQta2V5LWZvci1sYXJhdmVsLWVsaXNw"
   :db-database ":memory:"))

(laravel-deftest bbs-board-slug-routing-trip-and-anchor-escaping (:app (bbs-test-app) :seed t)
  ;; Board index renders seeded boards
  (thread-first (laravel-test-get "/")
                (laravel-assert-ok)
                (laravel-assert-see "Emacs板")
                (laravel-assert-see "ニュース速報"))
  ;; Slug route binding `/b/emacs' shows seeded thread with trip and >>1 anchor
  (thread-first (laravel-test-get "/b/emacs")
                (laravel-assert-ok)
                (laravel-assert-see "【laravel-elisp】"))
  ;; Thread #1 renders trip ◆, anchor <a class="anchor" href="#res-1">
  (let ((res (laravel-test-get "/b/emacs/threads/1")))
    (laravel-assert-ok res)
    (laravel-assert-see res "Taylor")
    (laravel-assert-see res "◆")
    (laravel-assert-see res "<a class=\"anchor\" href=\"#res-1\">&gt;&gt;1</a>"))
  ;; XSS payload with >>1 anchor is safely escaped while anchor still links
  (let* ((board (laravel-first (laravel-where (board-query) 'slug "emacs")))
         (th (bbs-create-thread board "XSS Check" "Anon#secret" "" ">>1 <script>alert(1)</script>" "127.0.0.1"))
         (page (laravel-test-get (format "/b/emacs/threads/%d" (plist-get th :id)))))
    (laravel-assert-ok page)
    (laravel-assert-see page "<a class=\"anchor\" href=\"#res-1\">&gt;&gt;1</a>")
    (laravel-assert-see page "&lt;script&gt;alert(1)&lt;/script&gt;")
    (laravel-assert-dont-see page "<script>alert(1)</script>")))

(laravel-deftest bbs-thread-float-age-vs-sage (:app (bbs-test-app) :seed t)
  (let* ((board (laravel-first (laravel-where (board-query) 'slug "news")))
         (t1 (bbs-create-thread board "Thread One" "" "" "First thread" "127.0.0.1")))
    (laravel-travel 10
      (let ((t2 (bbs-create-thread board "Thread Two" "" "" "Second thread" "127.0.0.1")))
        ;; Initially Thread Two is at the top (index 0) because bumped_at is newer
        (let* ((res (laravel-test-get-json "/api/boards/news"))
               (threads (plist-get (laravel-test-response-json res) :threads)))
          (should (= (plist-get (nth 0 threads) :id) (plist-get t2 :id)))
          (should (= (plist-get (nth 1 threads) :id) (plist-get t1 :id))))

        ;; Reply to Thread One with `sage' -> res_count increments, but Thread Two stays #1
        (laravel-travel 20
          (bbs-post-reply board (thread-find (plist-get t1 :id)) "" "sage" "sage reply" "127.0.0.1")
          (let* ((res (laravel-test-get-json "/api/boards/news"))
                 (threads (plist-get (laravel-test-response-json res) :threads)))
            (should (= (plist-get (nth 0 threads) :id) (plist-get t2 :id)))
            (should (= (plist-get (nth 1 threads) :res_count) 2))))

        ;; Reply to Thread One WITHOUT `sage' (age) -> Thread One floats to #1!
        (laravel-travel 30
          (bbs-post-reply board (thread-find (plist-get t1 :id)) "" "" "age reply" "127.0.0.1")
          (let* ((res (laravel-test-get-json "/api/boards/news"))
                 (threads (plist-get (laravel-test-response-json res) :threads)))
            (should (= (plist-get (nth 0 threads) :id) (plist-get t1 :id)))
            (should (= (plist-get (nth 0 threads) :res_count) 3))))))))

(laravel-deftest bbs-daily-id-rotates-at-midnight (:app (bbs-test-app) :seed t)
  (let ((id-day1-a (bbs-daily-author-id "vip" "192.0.2.10"))
        (id-day1-b (bbs-daily-author-id "vip" "192.0.2.10"))
        (id-other-ip (bbs-daily-author-id "vip" "192.0.2.99")))
    (should (equal id-day1-a id-day1-b))
    (should-not (equal id-day1-a id-other-ip))
    (laravel-travel (laravel-days 1)
      (let ((id-day2 (bbs-daily-author-id "vip" "192.0.2.10")))
        (should-not (equal id-day1-a id-day2))))))

(laravel-deftest bbs-1000-response-cap-and-range-filtering (:app (bbs-test-app) :seed t)
  (let* ((board (laravel-first (laravel-where (board-query) 'slug "vip")))
         (th (bbs-create-thread board "1000 Test" "" "" "First" "127.0.0.1")))
    ;; Simulate thread at res_count 999
    (setq th (thread-update th '(:res_count 999)))
    ;; 1000th response succeeds and locks thread
    (let ((res1000 (bbs-post-reply board th "" "" "1000!" "127.0.0.1")))
      (should (= (plist-get res1000 :res_number) 1000)))
    (let ((locked-th (thread-find (plist-get th :id))))
      (should (= (plist-get locked-th :locked) 1))
      ;; 1001st response is rejected with validation error
      (should-error
       (bbs-post-reply board locked-th "" "" "1001?" "127.0.0.1")
       :type 'laravel-validation-error)))
  ;; Range slicing (`l1', `1-1')
  (let* ((th1 (thread-find 1))
         (latest (laravel-test-get-json (format "/api/boards/emacs/threads/%d?range=l1" (plist-get th1 :id))))
         (posts (plist-get (laravel-test-response-json latest) :posts)))
    (should (= (length posts) 1))
    (should (= (plist-get (car posts) :res_number) 2))))

(laravel-deftest bbs-html-form-creates-thread-and-posts-reply (:app (bbs-test-app) :seed t)
  (let* ((board-page (laravel-test-get "/b/emacs"))
         (body (laravel-response-body board-page)))
    (should (string-match "name=\"_token\" value=\"\\([^\"]+\\)\"" body))
    (let ((tok (match-string 1 body)))
      ;; Create thread via HTML form
      (let ((res (laravel-test-post
                  "/b/emacs/threads"
                  (format "_token=%s&title=%s&name=%s&body=%s"
                          (url-hexify-string tok)
                          (url-hexify-string "Emacs 31 スレ")
                          (url-hexify-string "Elisper#mysecret")
                          (url-hexify-string "1ゲット！"))
                  nil
                  '(("Content-Type" . "application/x-www-form-urlencoded")))))
        (laravel-assert-redirect res "/b/emacs/threads/2"))
      ;; Post reply with sage via HTML form
      (let ((reply-res (laravel-test-post
                        "/b/emacs/threads/2/posts"
                        (format "_token=%s&name=&email=sage&body=%s"
                                (url-hexify-string tok)
                                (url-hexify-string ">>1\n保守sage"))
                        nil
                        '(("Content-Type" . "application/x-www-form-urlencoded")))))
        (laravel-assert-redirect reply-res "/b/emacs/threads/2#res-2"))
      (thread-first (laravel-test-get "/b/emacs/threads/2")
                    (laravel-assert-ok)
                    (laravel-assert-see "Emacs 31 スレ")
                    (laravel-assert-see "書き込みました (sage)")
                    (laravel-assert-see "◆")
                    (laravel-assert-see "保守sage")))))

(provide 'bbs-test)
;;; bbs-test.el ends here
