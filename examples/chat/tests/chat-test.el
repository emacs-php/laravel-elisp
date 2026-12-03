;;; chat-test.el --- Feature and live WebSocket tests for chat sample -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'json)

(let* ((this-dir (file-name-directory (or load-file-name buffer-file-name)))
       (app-dir (file-name-directory (directory-file-name this-dir)))
       (fw-lisp (expand-file-name "../../lisp" app-dir)))
  (add-to-list 'load-path fw-lisp)
  (load (expand-file-name "bootstrap/app.el" app-dir) nil t))

(require 'laravel-test)

(defun chat-test-app ()
  "Create an isolated in-memory chat app for testing."
  (chat-app-configure :env "testing" :db-database ":memory:"))

;;; Feature tests (with broadcast fake)

(laravel-deftest chat-renders-room-and-broadcasts-messages (:app (chat-test-app) :seed t)
  (thread-first (laravel-test-get "/")
                (laravel-assert-ok)
                (laravel-assert-see "雑談ロビー"))
  (thread-first (laravel-test-get "/rooms/lobby")
                (laravel-assert-ok)
                (laravel-assert-see "Welcome to Laravel-Elisp WebSocket Chat!")
                (laravel-assert-see "new WebSocket"))
  (laravel-fake-broadcasts)
  (thread-first (laravel-test-post-json
                 "/api/rooms/lobby/messages"
                 '(:sender "Alice" :body "Hello WebSocket!"))
                (laravel-assert-created)
                (laravel-assert-json-path "message.sender" "Alice"))
  (laravel-assert-database-has 'messages '(:sender "Alice" :body "Hello WebSocket!"))
  (laravel-assert-broadcasted
   "chat.lobby" "message-created"
   (lambda (data)
     (and (equal (plist-get data :sender) "Alice")
          (equal (plist-get data :body) "Hello WebSocket!")))))

;;; Live RFC 6455 WebSocket Client Helper & End-to-End Test

(defun chat-test--ws-connect (port)
  "Connect a real RFC 6455 WebSocket TCP client to 127.0.0.1:PORT."
  (let* ((key (base64-encode-string (laravel-random-bytes 16) t))
         (expected-accept (laravel-ws-accept-key key))
         (sock (make-network-process
                :name "ws-test-client"
                :buffer nil
                :host "127.0.0.1"
                :service port
                :sentinel #'ignore
                :coding 'binary
                :filter-multibyte nil)))
    (process-put sock 'raw-buf "")
    (process-put sock 'ws-upgraded nil)
    (process-put sock 'ws-inbox nil)
    (set-process-filter
     sock
     (lambda (p chunk)
       (if (not (process-get p 'ws-upgraded))
           (let ((buf (concat (process-get p 'raw-buf) chunk)))
             (process-put p 'raw-buf buf)
             (when (string-match "\r\n\r\n" buf)
               (let ((head (substring buf 0 (match-beginning 0)))
                     (rest (substring buf (match-end 0))))
                 (should (string-match-p "\\`HTTP/1\\.1 101 Switching Protocols" head))
                 (should (string-match-p
                          (regexp-quote (format "Sec-WebSocket-Accept: %s" expected-accept))
                          head))
                 (process-put p 'ws-upgraded t)
                 (process-put p 'raw-buf rest))))
         (let* ((buf (concat (process-get p 'raw-buf) chunk))
                (decoded (laravel-ws-decode-frames buf)))
           (process-put p 'raw-buf (cdr decoded))
           (dolist (f (car decoded))
             (process-put p 'ws-inbox (append (process-get p 'ws-inbox) (list f))))))))
    (process-send-string
     sock
     (concat
      "GET /ws HTTP/1.1\r\n"
      "Host: 127.0.0.1\r\n"
      "Upgrade: websocket\r\n"
      "Connection: Upgrade\r\n"
      (format "Sec-WebSocket-Key: %s\r\n" key)
      "Sec-WebSocket-Version: 13\r\n\r\n"))
    (let ((deadline (+ (float-time) 3.0)))
      (while (and (not (process-get sock 'ws-upgraded))
                  (< (float-time) deadline))
        (accept-process-output nil 0.01)))
    (should (process-get sock 'ws-upgraded))
    sock))

(defun chat-test--ws-send-json (sock plist)
  "Send masked JSON text frame PLIST over SOCK."
  (process-send-string sock (laravel-ws-encode-frame #x1 (laravel-json-encode plist) t)))

(defun chat-test--ws-wait-json (sock pred &optional timeout)
  "Wait until SOCK receives a JSON frame matching PRED, returning parsed plist."
  (let ((deadline (+ (float-time) (or timeout 3.0)))
        (found nil))
    (while (and (null found) (< (float-time) deadline))
      (let ((inbox (process-get sock 'ws-inbox))
            (kept nil))
        (dolist (f inbox)
          (if (and (null found) (= (plist-get f :opcode) #x1))
              (let ((parsed (json-parse-string
                             (decode-coding-string (plist-get f :payload) 'utf-8)
                             :object-type 'plist :array-type 'list
                             :null-object nil :false-object :json-false)))
                (if (funcall pred parsed)
                    (setq found parsed)
                  (push f kept)))
            (push f kept)))
        (process-put sock 'ws-inbox (nreverse kept)))
      (unless found
        (accept-process-output nil 0.01)))
    (should found)
    found))

(ert-deftest chat-live-websocket-pubsub-presence-whisper-and-http-broadcast ()
  (let ((app (chat-test-app)))
    (laravel-with-app app
      (laravel-boot app)
      (laravel-migrate app)
      (dolist (s (laravel-app-seeders app)) (funcall s app))
      (unwind-protect
          (let* ((srv (laravel-serve :host "127.0.0.1" :port 0 :app app :blocking nil))
               (port (cadr (process-contact srv)))
               (c1 (chat-test--ws-connect port))
               (c2 (chat-test--ws-connect port)))
          (unwind-protect
              (progn
                ;; Subscribe C1 to public chat.lobby and presence.chat.lobby
                (chat-test--ws-send-json c1 '(:event "subscribe" :channel "chat.lobby"))
                (chat-test--ws-wait-json c1 (lambda (m) (equal (plist-get m :event) "subscribed")))
                (chat-test--ws-send-json c1 '(:event "subscribe"
                                              :channel "presence.chat.lobby"
                                              :data (:name "Alice")))
                (let ((sub1 (chat-test--ws-wait-json
                             c1 (lambda (m)
                                  (and (equal (plist-get m :event) "subscribed")
                                       (equal (plist-get m :channel) "presence.chat.lobby"))))))
                  (should (= (length (plist-get (plist-get sub1 :data) :members)) 1)))

                ;; Subscribe C2 as Bob -> C1 receives presence member_added
                (chat-test--ws-send-json c2 '(:event "subscribe" :channel "chat.lobby"))
                (chat-test--ws-wait-json c2 (lambda (m) (equal (plist-get m :event) "subscribed")))
                (chat-test--ws-send-json c2 '(:event "subscribe"
                                              :channel "presence.chat.lobby"
                                              :data (:name "Bob")))
                (let ((joined (chat-test--ws-wait-json
                               c1 (lambda (m) (equal (plist-get m :event) "member_added")))))
                  (should (equal (plist-get (plist-get joined :data) :name) "Bob")))

                ;; Client whisper: C1 sends client-typing -> C2 receives it
                (chat-test--ws-send-json c1 '(:event "client-typing"
                                              :channel "chat.lobby"
                                              :data (:name "Alice")))
                (let ((typing (chat-test--ws-wait-json
                               c2 (lambda (m) (equal (plist-get m :event) "client-typing")))))
                  (should (equal (plist-get (plist-get typing :data) :name) "Alice")))

                ;; Real HTTP POST /api/rooms/lobby/messages over TCP -> both C1 & C2 receive broadcast!
                (let* ((http-sock (make-network-process
                                   :name "http-post-client"
                                   :buffer nil
                                   :host "127.0.0.1"
                                   :service port
                                   :sentinel #'ignore
                                   :coding 'binary))
                       (json-body (laravel-json-encode '(:sender "Alice" :body "こんにちはWS!")))
                       (wire-body (encode-coding-string json-body 'utf-8)))
                  (unwind-protect
                      (process-send-string
                       http-sock
                       (concat
                        "POST /api/rooms/lobby/messages HTTP/1.1\r\n"
                        "Host: 127.0.0.1\r\n"
                        "Content-Type: application/json\r\n"
                        "Accept: application/json\r\n"
                        (format "Content-Length: %d\r\n\r\n" (length wire-body))
                        wire-body))
                    (accept-process-output nil 0.05)
                    (when (process-live-p http-sock) (delete-process http-sock))))

                (let ((b1 (chat-test--ws-wait-json
                           c1 (lambda (m) (equal (plist-get m :event) "message-created"))))
                      (b2 (chat-test--ws-wait-json
                           c2 (lambda (m) (equal (plist-get m :event) "message-created")))))
                  (should (equal (plist-get (plist-get b1 :data) :body) "こんにちはWS!"))
                  (should (equal (plist-get (plist-get b2 :data) :sender) "Alice")))

                ;; RFC 6455 Ping -> Pong frame check
                (process-send-string c1 (laravel-ws-encode-frame #x9 "hi" t))
                (let ((deadline (+ (float-time) 2.0))
                      (got-pong nil))
                  (while (and (not got-pong) (< (float-time) deadline))
                    (dolist (f (process-get c1 'ws-inbox))
                      (when (= (plist-get f :opcode) #xA)
                        (setq got-pong (plist-get f :payload))))
                    (unless got-pong (accept-process-output nil 0.01)))
                  (should (equal got-pong "hi")))

                ;; Disconnect C2 -> C1 receives presence member_removed
                (process-send-string c2 (laravel-ws-encode-frame #x8 "" t))
                (let ((left (chat-test--ws-wait-json
                             c1 (lambda (m) (equal (plist-get m :event) "member_removed")))))
                  (should (equal (plist-get (plist-get left :data) :name) "Bob"))))
            (when (process-live-p c1) (delete-process c1))
            (when (process-live-p c2) (delete-process c2))))
      (laravel-stop-server)
      (laravel-db-close app)))))

(provide 'chat-test)
;;; chat-test.el ends here
