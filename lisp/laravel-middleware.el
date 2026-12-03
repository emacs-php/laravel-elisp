;;; laravel-middleware.el --- Middleware pipeline, session, CSRF, CORS, and rate limit -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Friends of Emacs-PHP development
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Provides the onion middleware pipeline, built-in error handler,
;; HTTP method override, memory & SQLite session storage with flash data,
;; CSRF token verification, CORS headers, and cache-backed rate limiting.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'xml)
(require 'laravel-core)
(require 'laravel-crypt)
(require 'laravel-http)
(require 'laravel-routing)
(require 'laravel-db)
(require 'laravel-cache)

;;; Pipeline execution

(defun laravel-run-pipeline (middlewares req final-fn)
  "Run MIDDLEWARES onion-style around REQ ending at FINAL-FN."
  (if (null middlewares)
      (funcall final-fn req)
    (let ((mw (car middlewares))
          (rest (cdr middlewares)))
      (funcall mw req (lambda (next-req)
                        (laravel-run-pipeline rest next-req final-fn))))))

;;; Session helpers & database schema

(defun laravel-session-create-table ()
  "Create the `sessions' database table for the `database' session driver."
  (laravel-schema-create 'sessions
    (lambda (table)
      (laravel-bp-string table 'id :unique t)
      (laravel-bp-foreign-id table 'user_id :nullable t)
      (laravel-bp-string table 'ip_address :nullable t)
      (laravel-bp-text table 'user_agent :nullable t)
      (laravel-bp-text table 'payload)
      (laravel-bp-integer table 'last_activity))))

(defun laravel--session-to-alist (sess)
  "Convert session hash-table SESS into a printable alist."
  (let (out)
    (maphash (lambda (k v)
               (push (cons k (if (hash-table-p v)
                                 (cons :_ht (laravel--session-to-alist v))
                               v))
                     out))
             sess)
    out))

(defun laravel--alist-to-session (alist)
  "Restore a session hash-table from ALIST."
  (let ((ht (make-hash-table :test 'equal)))
    (dolist (pair alist ht)
      (let ((k (car pair))
            (v (cdr pair)))
        (puthash k
                 (if (and (consp v) (eq (car v) :_ht))
                     (laravel--alist-to-session (cdr v))
                   v)
                 ht)))))

(defun laravel--session-load (sid app)
  "Load session hash-table for SID on APP, or nil if missing."
  (if (eq (laravel-app-session-driver app) 'database)
      (let ((row (car (laravel-db-select
                       "SELECT payload FROM sessions WHERE id = ?"
                       (list sid) app))))
        (when row
          (laravel--alist-to-session
           (car (read-from-string (plist-get row :payload))))))
    (gethash sid (laravel-app-session-store app))))

(defun laravel--session-save (sid sess req app)
  "Persist session SESS under SID for REQ on APP."
  (if (eq (laravel-app-session-driver app) 'database)
      (let ((payload (prin1-to-string (laravel--session-to-alist sess)))
            (uid (gethash :_auth_user_id sess))
            (ip (laravel-request-remote-addr req))
            (ua (laravel-request-header "user-agent" nil req))
            (now (laravel-now-unix)))
        (laravel-db-execute
         "INSERT INTO sessions (id, user_id, ip_address, user_agent, payload, last_activity)
          VALUES (?, ?, ?, ?, ?, ?)
          ON CONFLICT(id) DO UPDATE SET
            user_id = excluded.user_id,
            ip_address = excluded.ip_address,
            user_agent = excluded.user_agent,
            payload = excluded.payload,
            last_activity = excluded.last_activity"
         (list sid uid ip ua payload now)
         app))
    (puthash sid sess (laravel-app-session-store app))))

(defun laravel--session-destroy (sid app)
  "Delete session SID from APP's store."
  (if (eq (laravel-app-session-driver app) 'database)
      (laravel-db-execute "DELETE FROM sessions WHERE id = ?" (list sid) app)
    (remhash sid (laravel-app-session-store app))))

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

(defun laravel-session-regenerate (&optional req app)
  "Regenerate the session ID on REQ to prevent session fixation."
  (let* ((r (or req laravel-current-request))
         (a (laravel-app app))
         (old-sid (and r (laravel-request-session-id r)))
         (new-sid (laravel-random-hex 16)))
    (when r
      (when old-sid
        (laravel--session-destroy old-sid a))
      (setf (laravel-request-session-id r) new-sid)
      (laravel-session-put :_token (laravel-random-token 40) r))
    new-sid))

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

(defun laravel-old (field &optional default req)
  "Return flashed old input for FIELD from a failed validation redirect."
  (let ((old (laravel-session-get-flash :_old_input nil req)))
    (if old
        (or (laravel--lookup-plist-or-alist old field) default)
      default)))

(defun laravel-validation-error-for (field &optional req)
  "Return the first validation error message for FIELD, or nil."
  (let* ((errors (laravel-session-get-flash :errors nil req))
         (msgs (and errors (laravel--lookup-plist-or-alist errors field))))
    (if (listp msgs) (car msgs) msgs)))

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
  "Rewrite POST requests carrying `_method' or override header before routing."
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
         (cookie-name "laravel_session")
         (raw-cookie (laravel-request-cookie cookie-name nil req))
         (verified-id (and raw-cookie (laravel-verify raw-cookie app)))
         (sid (or verified-id (laravel-random-hex 16)))
         (sess (or (and verified-id (laravel--session-load verified-id app))
                   (make-hash-table :test 'equal))))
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
    (let* ((res (funcall next req))
           (final-sid (or (laravel-request-session-id req) sid)))
      (laravel--session-save final-sid sess req app)
      (when (or (not verified-id) (not (string= verified-id final-sid)))
        (laravel-response-with-cookie res cookie-name (laravel-sign final-sid app)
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

(defun laravel-make-cors-middleware (&optional opts)
  "Create CORS middleware using OPTS plist.
Supported keys: `:allow-origin', `:allow-methods', `:allow-headers'."
  (let ((origin (or (plist-get opts :allow-origin) "*"))
        (methods (or (plist-get opts :allow-methods)
                     "GET, POST, PUT, PATCH, DELETE, OPTIONS"))
        (headers (or (plist-get opts :allow-headers)
                     "Content-Type, Authorization, X-Requested-With, X-Inertia, X-CSRF-TOKEN, X-XSRF-TOKEN")))
    (lambda (req next)
      (let ((res (if (eq (laravel-request-method req) 'OPTIONS)
                     (laravel-make-response :status 204 :body "")
                   (funcall next req))))
        (laravel-response-with-header res "Access-Control-Allow-Origin" origin)
        (laravel-response-with-header res "Access-Control-Allow-Methods" methods)
        (laravel-response-with-header res "Access-Control-Allow-Headers" headers)
        res))))

(defun laravel-cors-middleware (req next)
  "Default permissive CORS middleware."
  (funcall (laravel-make-cors-middleware) req next))

(defun laravel-throttle (max-attempts decay-seconds &optional key-fn)
  "Create rate-limiting middleware allowing MAX-ATTEMPTS per DECAY-SECONDS.
Optional KEY-FN computes the limiter key from REQ."
  (lambda (req next)
    (let* ((app (laravel-app))
           (ident (if key-fn
                      (funcall key-fn req)
                    (format "%s:%s"
                            (laravel-request-remote-addr req)
                            (laravel-request-path req))))
           (cache-key (format "throttle:%s" ident))
           (entry (laravel-cache-get cache-key nil app))
           (now (laravel-now-unix))
           (count (if entry (car entry) 0))
           (reset-at (if entry (cdr entry) (+ now decay-seconds))))
      (when (>= count max-attempts)
        (laravel-abort 429 "Too Many Requests"
                       `(("Retry-After" . ,(number-to-string (max 1 (- reset-at now))))
                         ("X-RateLimit-Limit" . ,(number-to-string max-attempts))
                         ("X-RateLimit-Remaining" . "0"))))
      (let* ((new-count (1+ count))
             (ttl (max 1 (- reset-at now))))
        (laravel-cache-put cache-key (cons new-count reset-at) ttl app)
        (let ((res (funcall next req)))
          (laravel-response-with-header
           res "X-RateLimit-Limit" (number-to-string max-attempts))
          (laravel-response-with-header
           res "X-RateLimit-Remaining"
           (number-to-string (max 0 (- max-attempts new-count))))
          res)))))

(defun laravel-error-handler-middleware (req next)
  "Catch HTTP, validation, and runtime errors and render responses."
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
         (let* ((parsed (laravel-request-parsed req))
                (safe-old nil)
                (cur parsed))
           (while cur
             (let ((k (car cur))
                   (v (cadr cur)))
               (unless (memq k '(:password :password_confirmation :_token :_method))
                 (setq safe-old (plist-put safe-old k v))))
             (setq cur (cddr cur)))
           (laravel-session-flash :_old_input safe-old req))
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

;;; Content Negotiation & Mutation Response Helpers

(defmacro laravel-respond (&rest clauses)
  "Negotiate HTTP response lazily from CLAUSES plist.
Supported keys: `:req', `:status', `:json', `:inertia', `:html', `:text'."
  (declare (indent 0))
  (let ((r-sym (gensym "req-"))
        (req-expr (plist-get clauses :req))
        (status-expr (or (plist-get clauses :status) 200))
        (json-expr (plist-get clauses :json))
        (inertia-expr (plist-get clauses :inertia))
        (html-expr (plist-get clauses :html))
        (text-expr (plist-get clauses :text)))
    `(let ((,r-sym ,(or req-expr 'laravel-current-request)))
       (if (and ,r-sym (laravel-request-wants-json-p ,r-sym))
           (laravel-response-json ,json-expr ,status-expr)
         ,(cond
           (inertia-expr `(laravel-coerce-response ,inertia-expr))
           (html-expr `(let ((val ,html-expr))
                         (if (laravel-response-p val)
                             val
                           (laravel-response-html val ,status-expr))))
           (text-expr `(laravel-response-text ,text-expr ,status-expr))
           (json-expr `(laravel-response-json ,json-expr ,status-expr))
           (t '(laravel-make-response :status 204 :body "")))))))

(cl-defun laravel-respond-mutation (data &key (status 200) redirect route route-params flash req)
  "Return JSON DATA (STATUS) for API requests, or flash & redirect for Web."
  (let ((r (or req laravel-current-request)))
    (if (and r (laravel-request-wants-json-p r))
        (if (= status 204)
            (laravel-make-response :status 204 :body "")
          (laravel-response-json data status))
      (when (and flash r)
        (laravel-session-flash :status flash r))
      (cond
       (route (laravel-redirect-route route route-params))
       (redirect (laravel-redirect redirect))
       (t (laravel-redirect-back "/"))))))

(defun laravel-respond-created (data &rest opts)
  "Return 201 JSON DATA for API requests, or flash & redirect via OPTS."
  (apply #'laravel-respond-mutation data :status 201 opts))

(defun laravel-respond-updated (data &rest opts)
  "Return 200 JSON DATA for API requests, or flash & redirect via OPTS."
  (apply #'laravel-respond-mutation data :status 200 opts))

(defun laravel-respond-deleted (&rest opts)
  "Return 204 No Content for API requests, or flash & redirect via OPTS."
  (apply #'laravel-respond-mutation nil :status 204 opts))

(provide 'laravel-middleware)
;;; laravel-middleware.el ends here
