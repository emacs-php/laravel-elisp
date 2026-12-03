;;; server-test.el --- Live TCP HTTP server integration test -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'json)
(require 'test-helper)

(ert-deftest test-live-emacs-http-server-serves-requests ()
  (let ((app (funcall laravel-test-app-factory)))
    (laravel-boot app)
    (laravel-migrate app)
    (unwind-protect
        (let* ((proc (laravel-serve :host "127.0.0.1" :port 0 :app app :blocking nil))
               (port (cadr (process-contact proc)))
               (buf (generate-new-buffer " *http-client-test*"))
               (client (make-network-process
                        :name "test-http-client"
                        :buffer buf
                        :host "127.0.0.1"
                        :service port
                        :sentinel #'ignore
                        :coding 'binary)))
          (unwind-protect
              (progn
                (process-send-string
                 client
                 "GET /api/version HTTP/1.1\r\nHost: 127.0.0.1\r\nAccept: application/json\r\n\r\n")
                (let ((deadline (+ (float-time) 3.0)))
                  (while (and (process-live-p client) (< (float-time) deadline))
                    (accept-process-output nil 0.02)))
                (accept-process-output nil 0.02)
                (with-current-buffer buf
                  (let ((raw (buffer-string)))
                    (should (string-match-p "\\`HTTP/1\\.1 200 OK" raw))
                    (should (string-match "\r\n\r\n\\(.*\\)\\'" raw))
                    (let ((json (json-parse-string (match-string 1 raw) :object-type 'plist)))
                      (should (equal (plist-get json :laravel) laravel-version))))))
            (when (process-live-p client) (delete-process client))
            (when (buffer-live-p buf) (kill-buffer buf))))
      (laravel-stop-server)
      (laravel-db-close app))))

(provide 'server-test)
;;; server-test.el ends here
