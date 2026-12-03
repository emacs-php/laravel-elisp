;;; laravel-test.el --- ERT-integrated feature testing, client, and fakes -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Friends of Emacs-PHP development
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Provides `laravel-deftest' (wrapping `ert-deftest'), an in-process HTTP
;; test client (`laravel-test-get', `laravel-test-post', etc.) with cookie jar
;; & CSRF handling, fluent assertions, database assertions, time travel, and
;; event/queue fakes.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'json)
(require 'laravel)

(defvar laravel-test-app-factory nil
  "Zero-arg function returning a fresh `laravel-app' configured for testing.")

(defvar laravel-current-test-client nil
  "Active `laravel-test-client' dynamically bound inside `laravel-deftest'.")

(cl-defstruct (laravel-test-client
               (:constructor laravel--make-test-client)
               (:copier nil))
  "Stateful HTTP test client maintaining cookies, headers, and last response."
  (app nil)
  (cookies nil)
  (default-headers nil)
  (last-response nil))

(defun laravel-test-new-client (app &optional refresh-db)
  "Create a `laravel-test-client' for booted APP, optionally running migrations."
  (laravel-boot app)
  (when refresh-db
    (laravel-migrate app))
  (laravel--make-test-client :app app))

(defmacro laravel-deftest (name opts &rest body)
  "Define an ERT feature test NAME with OPTS plist and BODY.
OPTS supports:
  :app           Form returning `laravel-app' (or uses test factory)
  :refresh-db    Non-nil (default t) to run migrations on the test app
  :seed          Non-nil to run seeders after migrating
  :fake-storage  Non-nil to isolate storage disks in a temp directory"
  (declare (indent 2) (debug (&define name sexp def-body)))
  (let* ((app-expr (plist-get opts :app))
         (refresh-db (if (plist-member opts :refresh-db)
                         (plist-get opts :refresh-db)
                       t))
         (seed (plist-get opts :seed))
         (fake-storage (plist-get opts :fake-storage)))
    `(ert-deftest ,name ()
       (let* ((test-app ,(or app-expr
                             '(if laravel-test-app-factory
                                  (funcall laravel-test-app-factory)
                                (laravel-configure :env "testing" :db-database ":memory:"))))
              (laravel-current-test-client
               (laravel-test-new-client test-app ,refresh-db)))
         (laravel-with-app test-app
           (unwind-protect
               (progn
                 ,(when fake-storage
                    '(laravel-fake-storage test-app))
                 ,(when seed
                    '(dolist (s (laravel-app-seeders test-app))
                       (funcall s test-app)))
                 ,@body)
             (let ((fake-dir (gethash 'storage (laravel-app-fakes test-app))))
               (when (and (stringp fake-dir) (file-directory-p fake-dir))
                 (delete-directory fake-dir t)))
             (laravel-db-close test-app)))))))

;;; Test Client Requests

(defun laravel--test-client (&optional client)
  "Return CLIENT or `laravel-current-test-client'."
  (or client
      laravel-current-test-client
      (signal 'laravel-error '("No active `laravel-test-client'"))))

(defun laravel-test-with-headers (headers &optional client)
  "Add HEADERS alist to CLIENT and return CLIENT."
  (let ((c (laravel--test-client client)))
    (setf (laravel-test-client-default-headers c)
          (append (laravel-test-client-default-headers c) headers))
    c))

(defun laravel-test-with-inertia (&optional client)
  "Mark CLIENT requests with `X-Inertia: true' and return CLIENT."
  (laravel-test-with-headers '(("X-Inertia" . "true")) client))

(defun laravel-test-acting-as (user &optional client)
  "Authenticate as USER in CLIENT's session store for subsequent requests."
  (let* ((c (laravel--test-client client))
         (app (laravel-test-client-app c))
         (sid (or (cdr (assoc "laravel_session" (laravel-test-client-cookies c)))
                  nil))
         (actual-sid (or (and sid (laravel-verify sid app))
                         (laravel-random-hex 16)))
         (store (laravel-app-session-store app))
         (sess (or (gethash actual-sid store)
                   (let ((ht (make-hash-table :test 'equal)))
                     (puthash actual-sid ht store)
                     ht)))
         (uid (if (listp user) (plist-get user :id) user)))
    (puthash :_auth_user_id uid sess)
    (unless (gethash :_token sess)
      (puthash :_token (laravel-random-token 40) sess))
    (unless (and sid (laravel-verify sid app))
      (push (cons "laravel_session" (laravel-sign actual-sid app))
            (laravel-test-client-cookies c))
      (push (cons "XSRF-TOKEN" (gethash :_token sess))
            (laravel-test-client-cookies c)))
    c))

(defun laravel--test-update-cookies (client res)
  "Merge Set-Cookie headers from RES into CLIENT's cookie jar."
  (dolist (ck (laravel-response-cookies res))
    (let ((name (plist-get ck :name))
          (val (plist-get ck :value)))
      (setf (laravel-test-client-cookies client)
            (cons (cons name val)
                  (cl-remove-if (lambda (pair) (string= (car pair) name))
                                (laravel-test-client-cookies client)))))))

(defun laravel-test-request (method uri &optional body headers client)
  "Dispatch a test HTTP request METHOD URI with optional BODY, HEADERS on CLIENT."
  (let* ((c (laravel--test-client client))
         (app (laravel-test-client-app c))
         (qpos (string-match "\\?" uri))
         (path (if qpos (substring uri 0 qpos) uri))
         (qs (if qpos (substring uri (1+ qpos)) ""))
         (all-headers (append (laravel-test-client-default-headers c) headers))
         (xsrf (cdr (assoc "XSRF-TOKEN" (laravel-test-client-cookies c))))
         (req-headers (if (and xsrf (not (assoc "x-xsrf-token"
                                               (mapcar (lambda (kv) (cons (downcase (car kv)) (cdr kv)))
                                                       all-headers))))
                          (append all-headers (list (cons "X-XSRF-TOKEN" xsrf)))
                        all-headers))
         (raw-body (cond
                    ((null body) "")
                    ((stringp body) body)
                    (t (laravel-json-encode body))))
         (final-headers (if (and body (not (stringp body))
                                 (not (assoc "content-type"
                                             (mapcar (lambda (kv) (cons (downcase (car kv)) (cdr kv)))
                                                     req-headers))))
                            (append req-headers '(("Content-Type" . "application/json")))
                          req-headers))
         (req (laravel-make-request
               :method method
               :path path
               :query (laravel-parse-query-string qs)
               :headers final-headers
               :cookies (copy-alist (laravel-test-client-cookies c))
               :body raw-body))
         (res (laravel-handle-request app req)))
    (laravel--test-update-cookies c res)
    (setf (laravel-test-client-last-response c) res)
    res))

(defun laravel-test-get (uri &optional client headers)
  "Send a GET request to URI on CLIENT."
  (laravel-test-request 'GET uri nil headers client))

(defun laravel-test-post (uri &optional body client headers)
  "Send a POST request to URI with BODY on CLIENT."
  (laravel-test-request 'POST uri body headers client))

(defun laravel-test-put (uri &optional body client headers)
  "Send a PUT request to URI with BODY on CLIENT."
  (laravel-test-request 'PUT uri body headers client))

(defun laravel-test-patch (uri &optional body client headers)
  "Send a PATCH request to URI with BODY on CLIENT."
  (laravel-test-request 'PATCH uri body headers client))

(defun laravel-test-delete (uri &optional body client headers)
  "Send a DELETE request to URI with BODY on CLIENT."
  (laravel-test-request 'DELETE uri body headers client))

(defun laravel-test-get-json (uri &optional client)
  "Send a GET request with `Accept: application/json' to URI."
  (laravel-test-get uri client '(("Accept" . "application/json"))))

(defun laravel-test-post-json (uri &optional body client)
  "Send a POST JSON request to URI with BODY."
  (laravel-test-post uri body client '(("Accept" . "application/json")
                                       ("Content-Type" . "application/json"))))

(defun laravel-test-put-json (uri &optional body client)
  "Send a PUT JSON request to URI with BODY."
  (laravel-test-put uri body client '(("Accept" . "application/json")
                                      ("Content-Type" . "application/json"))))

(defun laravel-test-patch-json (uri &optional body client)
  "Send a PATCH JSON request to URI with BODY."
  (laravel-test-patch uri body client '(("Accept" . "application/json")
                                        ("Content-Type" . "application/json"))))

(defun laravel-test-delete-json (uri &optional body client)
  "Send a DELETE JSON request to URI with BODY."
  (laravel-test-delete uri body client '(("Accept" . "application/json")
                                         ("Content-Type" . "application/json"))))

(defun laravel-test-build-multipart (fields files &optional boundary)
  "Build an RFC 7578 multipart payload from FIELDS and FILES.
FIELDS is an alist of `(NAME . VALUE)'.  FILES is a list of plists
`(:name FIELD :filename NAME :mime TYPE :bytes BYTES)'.
Returns `(WIRE-BYTES . CONTENT-TYPE-HEADER)'."
  (let* ((b (or boundary (concat "----laravelElisp" (laravel-random-hex 8))))
         (chunks nil))
    (dolist (kv fields)
      (let* ((k (if (symbolp (car kv)) (symbol-name (car kv)) (car kv)))
             (v (encode-coding-string (format "%s" (or (cdr kv) "")) 'utf-8)))
        (push (encode-coding-string
               (format "--%s\r\nContent-Disposition: form-data; name=\"%s\"\r\n\r\n" b k)
               'utf-8)
              chunks)
        (push v chunks)
        (push "\r\n" chunks)))
    (dolist (f files)
      (let* ((fname (plist-get f :name))
             (filename (plist-get f :filename))
             (mime (or (plist-get f :mime) "application/octet-stream"))
             (raw (or (plist-get f :bytes) ""))
             (bytes (if (multibyte-string-p raw) (encode-coding-string raw 'utf-8) raw)))
        (push (encode-coding-string
               (format "--%s\r\nContent-Disposition: form-data; name=\"%s\"; filename=\"%s\"\r\nContent-Type: %s\r\n\r\n"
                       b fname filename mime)
               'utf-8)
              chunks)
        (push bytes chunks)
        (push "\r\n" chunks)))
    (push (encode-coding-string (format "--%s--\r\n" b) 'utf-8) chunks)
    (cons (apply #'concat (nreverse chunks))
          (format "multipart/form-data; boundary=%s" b))))

(defun laravel-test-post-multipart (uri fields files &optional client headers)
  "Send a POST `multipart/form-data' request to URI with FIELDS and FILES."
  (let* ((built (laravel-test-build-multipart fields files))
         (all-hdrs (append headers (list (cons "Content-Type" (cdr built))))))
    (laravel-test-post uri (car built) client all-hdrs)))

;;; Fluent Assertions

(defun laravel-assert-status (res expected)
  "Assert RES has HTTP status EXPECTED and return RES."
  (should (= (laravel-response-status res) expected))
  res)

(defun laravel-assert-ok (res)
  "Assert RES has HTTP 200 status and return RES."
  (laravel-assert-status res 200))

(defun laravel-assert-created (res)
  "Assert RES has HTTP 201 status and return RES."
  (laravel-assert-status res 201))

(defun laravel-assert-no-content (res)
  "Assert RES has HTTP 204 status and return RES."
  (laravel-assert-status res 204))

(defun laravel-assert-not-found (res)
  "Assert RES has HTTP 404 status and return RES."
  (laravel-assert-status res 404))

(defun laravel-assert-forbidden (res)
  "Assert RES has HTTP 403 status and return RES."
  (laravel-assert-status res 403))

(defun laravel-assert-unauthorized (res)
  "Assert RES has HTTP 401 status and return RES."
  (laravel-assert-status res 401))

(defun laravel-assert-redirect (res &optional location)
  "Assert RES is a 3xx redirect (optionally to LOCATION) and return RES."
  (should (memq (laravel-response-status res) '(301 302 303 307 308)))
  (when location
    (let ((actual (cdr (assoc "Location" (laravel-response-headers res)))))
      (should (equal actual location))))
  res)

(defun laravel-assert-header (res name expected)
  "Assert RES header NAME equals EXPECTED and return RES."
  (should (equal (cdr (assoc-string name (laravel-response-headers res) t))
                 expected))
  res)

(defun laravel-assert-see (res text)
  "Assert RES body contains TEXT and return RES."
  (should (string-match-p (regexp-quote text) (or (laravel-response-body res) "")))
  res)

(defun laravel-assert-dont-see (res text)
  "Assert RES body does not contain TEXT and return RES."
  (should-not (string-match-p (regexp-quote text) (or (laravel-response-body res) "")))
  res)

(defun laravel-test-response-json (res)
  "Parse RES body JSON into a plist."
  (json-parse-string (laravel-response-body res)
                     :object-type 'plist
                     :array-type 'list
                     :null-object nil
                     :false-object :json-false))

(defun laravel-assert-json (res &optional expected-plist)
  "Assert RES is valid JSON and optionally matches keys in EXPECTED-PLIST."
  (let ((parsed (laravel-test-response-json res)))
    (when expected-plist
      (let ((cur expected-plist))
        (while cur
          (let* ((k (car cur))
                 (v (cadr cur))
                 (actual (plist-get parsed k)))
            (should (equal actual v)))
          (setq cur (cddr cur)))))
    res))

(defun laravel-assert-json-path (res path expected)
  "Assert dotted JSON PATH (e.g. \"user.name\") in RES equals EXPECTED."
  (let* ((parsed (laravel-test-response-json res))
         (parts (split-string (if (symbolp path) (symbol-name path) path) "\\." t))
         (cur parsed))
    (dolist (p parts)
      (setq cur (laravel--lookup-plist-or-alist cur p)))
    (should (equal cur expected))
    res))

(defun laravel--test-extract-inertia-page (res)
  "Extract Inertia page plist from JSON or HTML `data-page' in RES."
  (let ((ct (or (cdr (assoc "Content-Type" (laravel-response-headers res))) "")))
    (if (string-match-p "application/json" ct)
        (laravel-test-response-json res)
      (let ((body (laravel-response-body res)))
        (should (string-match "data-page=\"\\([^\"]+\\)\"" body))
        (let* ((raw (match-string 1 body))
               (unescaped (replace-regexp-in-string
                           "&quot;" "\""
                           (replace-regexp-in-string
                            "&#39;" "'"
                            (replace-regexp-in-string
                             "&amp;" "&" raw)))))
          (json-parse-string unescaped :object-type 'plist :array-type 'list
                             :null-object nil :false-object :json-false))))))

(defun laravel-assert-inertia (res component)
  "Assert RES is an Inertia response for COMPONENT and return RES."
  (let ((page (laravel--test-extract-inertia-page res)))
    (should (equal (plist-get page :component) component)))
  res)

(defun laravel-assert-inertia-prop (res key expected)
  "Assert Inertia prop KEY in RES equals EXPECTED and return RES."
  (let* ((page (laravel--test-extract-inertia-page res))
         (props (plist-get page :props))
         (actual (laravel--lookup-plist-or-alist props key)))
    (should (equal actual expected)))
  res)

(defun laravel-assert-validation-errors (res &rest fields)
  "Assert RES is a 422 response containing validation errors for FIELDS."
  (laravel-assert-status res 422)
  (let* ((parsed (laravel-test-response-json res))
         (errs (plist-get parsed :errors)))
    (dolist (f fields)
      (should (laravel--lookup-plist-or-alist errs f))))
  res)

(defun laravel-assert-database-has (table where-plist)
  "Assert TABLE has at least one row matching WHERE-PLIST."
  (let ((qb (laravel-table table))
        (cur where-plist))
    (while cur
      (setq qb (laravel-where qb (car cur) (cadr cur)))
      (setq cur (cddr cur)))
    (should (laravel-exists-p qb))))

(defun laravel-assert-database-missing (table where-plist)
  "Assert TABLE has no rows matching WHERE-PLIST."
  (let ((qb (laravel-table table))
        (cur where-plist))
    (while cur
      (setq qb (laravel-where qb (car cur) (cadr cur)))
      (setq cur (cddr cur)))
    (should-not (laravel-exists-p qb))))

;;; Fakes

(defun laravel-fake-events (&optional app)
  "Enable event faking on APP."
  (puthash 'events t (laravel-app-fakes (laravel-app app))))

(defun laravel-assert-event-dispatched (event-sym &optional pred app)
  "Assert EVENT-SYM was dispatched (optionally matching PRED on payload)."
  (let* ((recorded (gethash 'events (laravel-app-fakes (laravel-app app))))
         (entries (and (listp recorded)
                       (cl-remove-if-not (lambda (kv) (eq (car kv) event-sym))
                                         recorded))))
    (should entries)
    (when pred
      (should (cl-some (lambda (kv) (funcall pred (cdr kv))) entries)))))

(defun laravel-fake-queue (&optional app)
  "Enable queue faking on APP."
  (puthash 'queue t (laravel-app-fakes (laravel-app app))))

(defun laravel-assert-job-pushed (job-sym &optional pred app)
  "Assert JOB-SYM was pushed to queue (optionally matching PRED on args)."
  (let* ((recorded (gethash 'queue (laravel-app-fakes (laravel-app app))))
         (entries (and (listp recorded)
                       (cl-remove-if-not (lambda (kv) (eq (car kv) job-sym))
                                         recorded))))
    (should entries)
    (when pred
      (should (cl-some (lambda (kv) (funcall pred (cdr kv))) entries)))))

(defun laravel-fake-broadcasts (&optional app)
  "Enable WebSocket broadcast faking on APP."
  (puthash 'broadcasts t (laravel-app-fakes (laravel-app app))))

(defun laravel-assert-broadcasted (channel event-name &optional pred app)
  "Assert EVENT-NAME was broadcasted on CHANNEL (optionally matching PRED)."
  (let* ((ch (if (symbolp channel) (symbol-name channel) channel))
         (ev (if (symbolp event-name) (symbol-name event-name) event-name))
         (recorded (gethash 'broadcasts (laravel-app-fakes (laravel-app app))))
         (entries (and (listp recorded)
                       (cl-remove-if-not
                        (lambda (item)
                          (and (equal (plist-get item :channel) ch)
                               (equal (plist-get item :event) ev)))
                        recorded))))
    (should entries)
    (when pred
      (should (cl-some (lambda (item) (funcall pred (plist-get item :data))) entries)))))

(defun laravel-fake-storage (&optional app)
  "Redirect storage disks on APP to a temporary isolated directory."
  (let ((dir (make-temp-file "laravel-storage-" t)))
    (puthash 'storage dir (laravel-app-fakes (laravel-app app)))
    dir))

(defun laravel-assert-storage-exists (rel-path &optional disk app)
  "Assert REL-PATH exists on storage DISK for APP."
  (should (laravel-storage-exists-p rel-path disk app)))

(defun laravel-assert-storage-missing (rel-path &optional disk app)
  "Assert REL-PATH does not exist on storage DISK for APP."
  (should-not (laravel-storage-exists-p rel-path disk app)))

(defun laravel--recorded-http-exchanges (&optional app)
  "Return recorded `(CLIENT-REQUEST . CLIENT-RESPONSE)' pairs on APP."
  (let ((state (gethash 'http (laravel-app-fakes (laravel-app app)))))
    (and (listp state) (plist-get state :recorded))))

(defun laravel--match-http-exchange-p (pair pred-or-url)
  "Test recorded HTTP PAIR against URL pattern string or predicate PRED-OR-URL."
  (let ((req (car pair))
        (res (cdr pair)))
    (cond
     ((stringp pred-or-url)
      (string-match-p (laravel--wildcard-to-regexp pred-or-url)
                      (laravel-client-request-url req)))
     ((functionp pred-or-url)
      (if (= (cdr (func-arity pred-or-url)) 1)
          (funcall pred-or-url req)
        (funcall pred-or-url req res)))
     (t nil))))

(defun laravel-assert-http-sent (pred-or-url &optional app)
  "Assert at least one outgoing HTTP request matched PRED-OR-URL."
  (let ((recorded (laravel--recorded-http-exchanges app)))
    (should (cl-some (lambda (pair) (laravel--match-http-exchange-p pair pred-or-url))
                     recorded))))

(defun laravel-assert-http-not-sent (pred-or-url &optional app)
  "Assert no outgoing HTTP request matched PRED-OR-URL."
  (let ((recorded (laravel--recorded-http-exchanges app)))
    (should-not (cl-some (lambda (pair) (laravel--match-http-exchange-p pair pred-or-url))
                         recorded))))

(defun laravel-assert-http-sent-count (expected &optional app)
  "Assert exactly EXPECTED outgoing HTTP requests were recorded."
  (should (= (length (laravel--recorded-http-exchanges app)) expected)))

(defun laravel-assert-http-nothing-sent (&optional app)
  "Assert zero outgoing HTTP requests were recorded."
  (laravel-assert-http-sent-count 0 app))

(defun laravel-fake-mail (&optional app)
  "Enable mail faking on APP."
  (puthash 'mail t (laravel-app-fakes (laravel-app app))))

(defun laravel-assert-mail-sent (mailable-or-pred &optional pred app)
  "Assert mail matching MAILABLE-OR-PRED (and optional PRED) was sent."
  (let* ((recorded (gethash 'mail (laravel-app-fakes (laravel-app app))))
         (items (if (listp recorded) recorded nil))
         (matched (cl-remove-if-not
                   (lambda (msg)
                     (and (cond
                           ((symbolp mailable-or-pred)
                            (eq (plist-get msg :mailable) mailable-or-pred))
                           ((functionp mailable-or-pred)
                            (funcall mailable-or-pred msg))
                           (t t))
                          (or (null pred) (funcall pred msg))))
                   items)))
    (should matched)))

(defun laravel-assert-mail-not-sent (mailable-sym &optional app)
  "Assert mailable MAILABLE-SYM was not sent."
  (let* ((recorded (gethash 'mail (laravel-app-fakes (laravel-app app))))
         (items (if (listp recorded) recorded nil)))
    (should-not (cl-some (lambda (msg) (eq (plist-get msg :mailable) mailable-sym))
                         items))))

(defun laravel-assert-mail-nothing-sent (&optional app)
  "Assert no emails were sent on APP."
  (let ((recorded (gethash 'mail (laravel-app-fakes (laravel-app app)))))
    (should (or (null recorded) (eq recorded t)))))

(defun laravel-fake-notifications (&optional app)
  "Enable notification faking on APP."
  (puthash 'notifications t (laravel-app-fakes (laravel-app app))))

(defun laravel-assert-notification-sent (notifiable notif-sym &optional pred app)
  "Assert NOTIF-SYM was sent to NOTIFIABLE (optionally matching PRED)."
  (let* ((recorded (gethash 'notifications (laravel-app-fakes (laravel-app app))))
         (items (if (listp recorded) recorded nil))
         (target-id (if (listp notifiable) (plist-get notifiable :id) notifiable))
         (matched (cl-remove-if-not
                   (lambda (entry)
                     (let* ((n (plist-get entry :notifiable))
                            (nid (if (listp n) (plist-get n :id) n)))
                       (and (equal nid target-id)
                            (eq (plist-get entry :type) notif-sym)
                            (or (null pred) (funcall pred entry)))))
                   items)))
    (should matched)))

(defun laravel-assert-notification-not-sent (notifiable notif-sym &optional app)
  "Assert NOTIF-SYM was not sent to NOTIFIABLE."
  (let* ((recorded (gethash 'notifications (laravel-app-fakes (laravel-app app))))
         (items (if (listp recorded) recorded nil))
         (target-id (if (listp notifiable) (plist-get notifiable :id) notifiable)))
    (should-not (cl-some (lambda (entry)
                           (let* ((n (plist-get entry :notifiable))
                                  (nid (if (listp n) (plist-get n :id) n)))
                             (and (equal nid target-id)
                                  (eq (plist-get entry :type) notif-sym))))
                         items))))

(defun laravel-assert-process-ran (pred-or-cmd &optional app)
  "Assert a faked subprocess matching PRED-OR-CMD ran on APP."
  (let* ((state (gethash 'processes (laravel-app-fakes (laravel-app app))))
         (recorded (and (listp state) (plist-get state :recorded))))
    (should (cl-some
             (lambda (res)
               (let ((cmd-str (string-join (plist-get res :command) " ")))
                 (cond
                  ((stringp pred-or-cmd)
                   (string-match-p (laravel--wildcard-to-regexp pred-or-cmd) cmd-str))
                  ((functionp pred-or-cmd)
                   (funcall pred-or-cmd res))
                  (t nil))))
             recorded))))

(provide 'laravel-test)
;;; laravel-test.el ends here
