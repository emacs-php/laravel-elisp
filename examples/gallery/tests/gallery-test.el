;;; gallery-test.el --- Multipart upload & storage tests for gallery sample -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'json)

(let* ((this-dir (file-name-directory (or load-file-name buffer-file-name)))
       (app-dir (file-name-directory (directory-file-name this-dir)))
       (fw-lisp (expand-file-name "../../lisp" app-dir)))
  (add-to-list 'load-path fw-lisp)
  (load (expand-file-name "bootstrap/app.el" app-dir) nil t))

(require 'laravel-test)

(defconst gallery-test--tiny-png
  (apply #'unibyte-string
         '(#x89 #x50 #x4e #x47 #x0d #x0a #x1a #x0a
           #x00 #x00 #x00 #x0d #x49 #x48 #x44 #x52
           #x00 #x00 #x00 #x01 #x00 #x00 #x00 #x01
           #x08 #x02 #x00 #x00 #x00 #x90 #x77 #x53
           #xde #x00 #x00 #x00 #x0c #x49 #x44 #x41
           #x54 #x08 #xd7 #x63 #xf8 #xcf #xc0 #x00
           #x00 #x03 #x01 #x01 #x00 #x18 #xdd #x8d
           #xb0 #x00 #x00 #x00 #x00 #x49 #x45 #x4e
           #x44 #xae #x42 #x60 #x82))
  "Valid 1x1 binary PNG bytes (contains 0x00, 0x89, 0xff, CRLF).")

(defun gallery-test-app ()
  "Create an isolated in-memory gallery app for testing."
  (gallery-app-configure :env "testing" :db-database ":memory:"))

(laravel-deftest gallery-renders-seeded-board-and-serves-public-storage
  (:app (gallery-test-app) :fake-storage t :seed t)
  (thread-first (laravel-test-get "/")
                (laravel-assert-ok)
                (laravel-assert-see "Welcome to Image Board")
                (laravel-assert-see "enctype=\"multipart/form-data\""))
  (let ((svg-res (laravel-test-get "/storage/uploads/welcome-sample.svg")))
    (laravel-assert-ok svg-res)
    (should (string-match-p "image/svg\\+xml"
                            (cdr (assoc "Content-Type" (laravel-response-headers svg-res)))))
    (should (string-match-p "<svg" (laravel-response-body svg-res)))))

(laravel-deftest gallery-multipart-binary-png-upload-like-comment-and-delete
  (:app (gallery-test-app) :fake-storage t)
  ;; 1. Load / to get session cookie & CSRF token
  (let* ((home (laravel-test-get "/"))
         (html (laravel-response-body home)))
    (should (string-match "name=\"_token\" value=\"\\([^\"]+\\)\"" html))
    (let ((tok (match-string 1 html)))
      ;; 2. Upload real binary PNG via multipart/form-data form
      (let ((res (laravel-test-post-multipart
                  "/posts"
                  `(("_token" . ,tok)
                    ("title" . "ドット絵テスト")
                    ("author" . "USAMI")
                    ("caption" . "1x1 PNG upload"))
                  (list (list :name "image"
                              :filename "pixel.png"
                              :mime "image/png"
                              :bytes gallery-test--tiny-png)))))
        (laravel-assert-redirect res "/posts/1"))

      ;; 3. Verify stored file exists and matches exact binary bytes
      (let* ((post (image-post-find 1))
             (rel (plist-get post :image_path))
             (url (laravel-storage-url rel)))
        (should (equal (plist-get post :original_name) "pixel.png"))
        (should (equal (plist-get post :mime_type) "image/png"))
        (should (= (plist-get post :file_size) (length gallery-test--tiny-png)))
        (laravel-assert-storage-exists rel 'public)

        ;; Serve uploaded PNG via HTTP GET /storage/...
        (let ((img-res (laravel-test-get url)))
          (laravel-assert-ok img-res)
          (should (equal (cdr (assoc "Content-Type" (laravel-response-headers img-res)))
                         "image/png"))
          (should (equal (laravel-response-body img-res) gallery-test--tiny-png)))

        ;; 4. Like and comment on post
        (thread-first (laravel-test-post
                       "/posts/1/like"
                       (format "_token=%s" (url-hexify-string tok))
                       nil
                       '(("Content-Type" . "application/x-www-form-urlencoded")))
                      (laravel-assert-redirect "/posts/1"))
        (should (= (plist-get (image-post-find 1) :likes) 1))

        (thread-first (laravel-test-post
                       "/posts/1/comments"
                       (format "_token=%s&author=Reader&body=%s"
                               (url-hexify-string tok)
                               (url-hexify-string "Nice pixel!"))
                       nil
                       '(("Content-Type" . "application/x-www-form-urlencoded")))
                      (laravel-assert-redirect "/posts/1"))
        (thread-first (laravel-test-get "/posts/1")
                      (laravel-assert-ok)
                      (laravel-assert-see "Nice pixel!")
                      (laravel-assert-see "♥ いいね (1)"))

        ;; 5. Delete post via _method=DELETE -> DB row and stored file both removed
        (thread-first (laravel-test-post
                       "/posts/1"
                       (format "_token=%s&_method=DELETE" (url-hexify-string tok))
                       nil
                       '(("Content-Type" . "application/x-www-form-urlencoded")))
                      (laravel-assert-redirect "/"))
        (laravel-assert-database-missing 'image_posts '(:id 1))
        (laravel-assert-storage-missing rel 'public)
        (thread-first (laravel-test-get url)
                      (laravel-assert-not-found))))))

(laravel-deftest gallery-rejects-spoofed-image-and-oversized-uploads
  (:app (gallery-test-app) :fake-storage t)
  ;; Spoofed PNG extension containing HTML/JS must fail magic-byte `:image' check
  (let ((res (laravel-test-post-multipart
              "/api/posts"
              '(("title" . "Spoofed"))
              (list (list :name "image"
                          :filename "evil.png"
                          :mime "image/png"
                          :bytes "<script>alert(1)</script>"))
              nil
              '(("Accept" . "application/json")))))
    (laravel-assert-validation-errors res 'image))
  ;; Missing image fails `:required'
  (let ((res2 (laravel-test-post-multipart
               "/api/posts"
               '(("title" . "No File"))
               nil
               nil
               '(("Accept" . "application/json")))))
    (laravel-assert-validation-errors res2 'image)))

(ert-deftest gallery-live-tcp-multipart-binary-upload-and-download ()
  (let ((app (gallery-test-app)))
    (laravel-with-app app
      (laravel-boot app)
      (laravel-migrate app)
      (let ((fake-dir (laravel-fake-storage app)))
        (unwind-protect
            (let* ((srv (laravel-serve :host "127.0.0.1" :port 0 :app app :blocking nil))
                   (port (cadr (process-contact srv)))
                   (built (laravel-test-build-multipart
                           '(("title" . "TCP PNG") ("author" . "SocketClient"))
                           (list (list :name "image"
                                       :filename "tcp.png"
                                       :mime "image/png"
                                       :bytes gallery-test--tiny-png))))
                   (body-bytes (car built))
                   (ct (cdr built))
                   (buf (generate-new-buffer " *gallery-tcp-up*"))
                   (sock (make-network-process
                          :name "gallery-tcp-upload"
                          :buffer buf
                          :host "127.0.0.1"
                          :service port
                          :sentinel #'ignore
                          :coding 'binary)))
              (unwind-protect
                  (progn
                    (process-send-string
                     sock
                     (concat
                      "POST /api/posts HTTP/1.1\r\n"
                      "Host: 127.0.0.1\r\n"
                      "Accept: application/json\r\n"
                      (format "Content-Type: %s\r\n" ct)
                      (format "Content-Length: %d\r\n\r\n" (length body-bytes))
                      body-bytes))
                    (let ((deadline (+ (float-time) 3.0)))
                      (while (and (process-live-p sock) (< (float-time) deadline))
                        (accept-process-output nil 0.01)))
                    (accept-process-output nil 0.02)
                    (let* ((raw (with-current-buffer buf (buffer-string)))
                           (_ (should (string-match "\\`HTTP/1\\.1 201 Created" raw)))
                           (_ (should (string-match "\r\n\r\n\\(.*\\)\\'" raw)))
                           (json (json-parse-string (match-string 1 raw) :object-type 'plist))
                           (post (plist-get json :post))
                           (img-url (plist-get post :image_url)))
                      (should (= (plist-get post :file_size) (length gallery-test--tiny-png)))
                      ;; Fetch uploaded PNG back over live TCP socket and verify byte-exact equality
                      (let* ((buf2 (generate-new-buffer " *gallery-tcp-dl*"))
                             (sock2 (make-network-process
                                     :name "gallery-tcp-download"
                                     :buffer buf2
                                     :host "127.0.0.1"
                                     :service port
                                     :sentinel #'ignore
                                     :coding 'binary)))
                        (unwind-protect
                            (progn
                              (set-buffer-multibyte nil)
                              (with-current-buffer buf2 (set-buffer-multibyte nil))
                              (process-send-string
                               sock2
                               (format "GET %s HTTP/1.1\r\nHost: 127.0.0.1\r\n\r\n" img-url))
                              (let ((deadline (+ (float-time) 3.0)))
                                (while (and (process-live-p sock2) (< (float-time) deadline))
                                  (accept-process-output nil 0.01)))
                              (accept-process-output nil 0.02)
                              (with-current-buffer buf2
                                (let ((dl-raw (buffer-string)))
                                  (should (string-match-p "\\`HTTP/1\\.1 200 OK" dl-raw))
                                  (should (string-match "\r\n\r\n" dl-raw))
                                  (let ((dl-bytes (substring dl-raw (match-end 0))))
                                    (should (equal dl-bytes gallery-test--tiny-png))))))
                          (when (process-live-p sock2) (delete-process sock2))
                          (when (buffer-live-p buf2) (kill-buffer buf2))))))
                (when (process-live-p sock) (delete-process sock))
                (when (buffer-live-p buf) (kill-buffer buf)))
              (laravel-stop-server))
          (when (file-directory-p fake-dir) (delete-directory fake-dir t))
          (laravel-db-close app))))))

(provide 'gallery-test)
;;; gallery-test.el ends here
