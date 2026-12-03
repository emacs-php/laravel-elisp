;;; laravel-middleware.el --- Middleware pipeline, session, CSRF, and error handling -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Friends of Emacs-PHP development
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Provides the onion middleware pipeline, built-in error handler,
;; HTTP method override, cookie-backed session storage with flash data,
;; and CSRF token verification.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'xml)
(require 'laravel-core)
(require 'laravel-crypt)
(require 'laravel-http)
(require 'laravel-routing)

;;; Pipeline execution

(defun laravel-run-pipeline (middlewares req final-fn)
  "Run MIDDLEWARES onion-style around REQ ending at FINAL-FN."
  (if (null middlewares)
      (funcall final-fn req)
    (let ((mw (car middlewares))
          (rest (cdr middlewares)))
      (funcall mw req (lambda (next-req)
                        (laravel-run-pipeline rest next-req final-fn))))))

;;; Session helpers

(defun laravel-session-get (key &optional default req)
  "Get KEY from current request session, or DEFAULT."
  (let* ((r (or req laravel-current-request))
         (sess (and r (laravel-request-session r))))
    (if (hash-table-p sess)
        (gethash key sess default)
      default)))

(defun laravel-session-put (key value &optional req)
  "Set KEY to VALUE in current request session."
  (let* ((r (or req laravel-current-request))
         (sess (and r (laravel-request-session r))))
    (when (hash-table-p sess)
      (puthash key value sess))
    value))

(defun laravel-session-forget (key &optional req)
  "Remove KEY from current request session."
  (let* ((r (or req laravel-current-request))
         (sess (and r (laravel-request-session r))))
    (when (hash-table-p sess)
      (remhash key sess))))

(defun laravel-session-flash (key value &optional req)
  "Flash KEY=VALUE to the session for the next request."
  (let* ((r (or req laravel-current-request))
         (flash (or (laravel-session-get :_flash_next nil r)
                    (make-hash-table :test 'equal))))
    (puthash key value flash)
    (laravel-session-put :_flash_next flash r)
    value))

(defun laravel-session-get-flash (key &optional default req)
  "Read flashed KEY from the previous request."
  (let ((flash (laravel-session-get :_flash_now nil req)))
    (if (hash-table-p flash)
        (gethash key flash default)
      default)))

(defun laravel-csrf-token (&optional req)
  "Return (or generate) the CSRF token for the active session."
  (let* ((r (or req laravel-current-request))
         (tok (laravel-session-get :_token nil r)))
    (or tok
        (let ((new-tok (laravel-random-token 40)))
          (laravel-session-put :_token new-tok r)
          new-tok))))

;;; Built-in middleware

(defun laravel-method-override-middleware (req next)
  "Rewrite POST requests carrying `_method' or `X-HTTP-Method-Override' before routing."
  (when (eq (laravel-request-method req) 'POST)
    (let ((override (or (laravel-request-header "x-http-method-override" nil req)
                        (laravel-request-input "_method" nil req))))
      (when (and (stringp override)
                 (member (upcase override) '("PUT" "PATCH" "DELETE")))
        (setf (laravel-request-method req) (intern (upcase override))))))
  (funcall next req))

(defun laravel-session-middleware (req next)
  "Load or create session state for REQ and persist cookies & flash data."
  (let* ((app (laravel-app))
         (store (laravel-app-session-store app))
         (cookie-name "laravel_session")
         (raw-cookie (laravel-request-cookie cookie-name nil req))
         (verified-id (and raw-cookie (laravel-verify raw-cookie app)))
         (sid (or verified-id (laravel-random-hex 16)))
         (sess (or (gethash sid store)
                   (let ((ht (make-hash-table :test 'equal)))
                     (puthash sid ht store)
                     ht))))
    ;; Rotate flash: move :_flash_next -> :_flash_now
    (let ((next-flash (gethash :_flash_next sess)))
      (if (hash-table-p next-flash)
          (puthash :_flash_now next-flash sess)
        (remhash :_flash_now sess))
      (remhash :_flash_next sess))
    (unless (gethash :_token sess)
      (puthash :_token (laravel-random-token 40) sess))
    (setf (laravel-request-session-id req) sid
          (laravel-request-session req) sess)
    (let ((res (funcall next req)))
      (puthash sid sess store)
      (when (or (not verified-id) (not (string= verified-id sid)))
        (laravel-response-with-cookie res cookie-name (laravel-sign sid app)
                                      :path "/" :http-only t :same-site "Lax"))
      (laravel-response-with-cookie res "XSRF-TOKEN" (gethash :_token sess)
                                    :path "/" :http-only nil :same-site "Lax")
      res)))

(defun laravel-csrf-middleware (req next)
  "Verify CSRF token on state-changing requests (POST, PUT, PATCH, DELETE)."
  (if (memq (laravel-request-method req) '(GET HEAD OPTIONS))
      (funcall next req)
    (let* ((session-tok (laravel-session-get :_token nil req))
           (sent-tok (or (laravel-request-header "x-csrf-token" nil req)
                         (laravel-request-header "x-xsrf-token" nil req)
                         (laravel-request-input "_token" nil req))))
      (if (and session-tok sent-tok
               (laravel-constant-time-equal-p session-tok sent-tok))
          (funcall next req)
        (laravel-abort 419 "CSRF token mismatch")))))

(defun laravel-error-handler-middleware (req next)
  "Catch Laravel HTTP/validation errors and unexpected Lisp errors into responses."
  (condition-case err
      (funcall next req)
    (laravel-validation-error
     (let* ((data (cdr err))
            (errors (nth 1 data))
            (errors-alist (if (listp errors) errors nil)))
       (if (or (laravel-request-wants-json-p req)
               (not (laravel-request-session req)))
           (laravel-response-json
            (list :message "The given data was invalid."
                  :errors errors-alist)
            422)
         (laravel-session-flash :errors errors-alist req)
         (laravel-redirect-back "/"))))
    (laravel-http-error
     (let* ((data (cdr err))
            (status (car data))
            (msg (or (cadr data) (format "HTTP %d" status)))
            (headers (nth 2 data)))
       (if (laravel-request-wants-json-p req)
           (laravel-response-json (list :message msg) status headers)
         (laravel-response-html
          (format "<!doctype html><html><body><h1>%d</h1><p>%s</p></body></html>"
                  status (xml-escape-string msg))
          status headers))))
    (error
     (let ((msg (error-message-string err))
           (debug (and laravel-current-app (laravel-app-debug laravel-current-app))))
       (laravel-log 'error "Unhandled exception on %s %s: %s"
                    (laravel-request-method req) (laravel-request-path req) msg)
       (if (laravel-request-wants-json-p req)
           (laravel-response-json
            (if debug
                (list :message msg)
              (list :message "Server Error"))
            500)
         (laravel-response-html
          (if debug
              (format "<!doctype html><html><body><h1>500 Server Error</h1><pre>%s</pre></body></html>"
                      (xml-escape-string msg))
            "<!doctype html><html><body><h1>500 Server Error</h1></body></html>")
          500))))))

(provide 'laravel-middleware)
;;; laravel-middleware.el ends here
