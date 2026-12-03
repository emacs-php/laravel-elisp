;;; laravel-http.el --- HTTP request, response, and native Emacs server -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Friends of Emacs-PHP development
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Provides `laravel-request', `laravel-response', JSON/form body parsing,
;; response coercion, HTTP/1.1 wire parsing & serialization, and an
;; Emacs-native non-blocking HTTP server via `make-network-process'.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'url-parse)
(require 'url-util)
(require 'json)
(require 'laravel-core)

;;; Request structure

(cl-defstruct (laravel-request
               (:constructor laravel--make-request)
               (:copier nil))
  "Represents an incoming HTTP request."
  (method 'GET)
  (path "/")
  (query nil)
  (headers nil)
  (cookies nil)
  (body "")
  (parsed-body :unparsed)
  (route-params nil)
  (route nil)
  (session nil)
  (session-id nil)
  (user nil)
  (remote-addr "127.0.0.1"))

(defun laravel-request (&optional req)
  "Return REQ or the active `laravel-current-request'."
  (or req
      laravel-current-request
      (signal 'laravel-error '("No active HTTP request in dynamic scope"))))

(defun laravel-make-request (&rest args)
  "Create a `laravel-request' from keyword ARGS."
  (let ((req (apply #'laravel--make-request args)))
    (when (stringp (laravel-request-method req))
      (setf (laravel-request-method req)
            (intern (upcase (laravel-request-method req)))))
    (setf (laravel-request-headers req)
          (mapcar (lambda (kv) (cons (downcase (car kv)) (cdr kv)))
                  (laravel-request-headers req)))
    (unless (laravel-request-cookies req)
      (let ((cookie-hdr (cdr (assoc "cookie" (laravel-request-headers req)))))
        (when cookie-hdr
          (setf (laravel-request-cookies req)
                (laravel--parse-cookie-header cookie-hdr)))))
    req))

(defun laravel--parse-cookie-header (header)
  "Parse HTTP Cookie HEADER into an alist of (NAME . VALUE)."
  (let (out)
    (dolist (part (split-string header ";" t "[ \t]+"))
      (when (string-match "\\`\\([^=]+\\)=\\(.*\\)\\'" part)
        (push (cons (string-trim (match-string 1 part))
                    (url-unhex-string (string-trim (match-string 2 part))))
              out)))
    (nreverse out)))

(defun laravel-parse-query-string (qs)
  "Parse URL query string QS into an alist of (KEY . VALUE)."
  (if (or (null qs) (string-empty-p qs))
      nil
    (let (out)
      (dolist (pair (split-string qs "&" t))
        (let* ((eq-pos (string-match "=" pair))
               (raw-k (if eq-pos (substring pair 0 eq-pos) pair))
               (raw-v (if eq-pos (substring pair (1+ eq-pos)) ""))
               (k (url-unhex-string (replace-regexp-in-string "+" " " raw-k)))
               (v (url-unhex-string (replace-regexp-in-string "+" " " raw-v))))
          (push (cons k v) out)))
      (nreverse out))))


(defun laravel-request-parsed (req)
  "Return parsed body (plist) for REQ, parsing JSON or form-urlencoded on demand."
  (let ((cached (laravel-request-parsed-body req)))
    (if (not (eq cached :unparsed))
        cached
      (let* ((raw (or (laravel-request-body req) ""))
             (ct (downcase (or (laravel-request-header "content-type" nil req) "")))
             (parsed
              (cond
               ((string-empty-p (string-trim raw)) nil)
               ((or (string-match-p "application/json" ct)
                    (string-match-p "\\`[ \t\n]*[{\\[]" raw))
                (condition-case nil
                    (json-parse-string raw :object-type 'plist :array-type 'list
                                       :null-object nil :false-object :json-false)
                  (error nil)))
               ((string-match-p "application/x-www-form-urlencoded" ct)
                (let (plist)
                  (dolist (kv (laravel-parse-query-string raw))
                    (setq plist (plist-put plist (intern (concat ":" (car kv))) (cdr kv))))
                  plist))
               (t nil))))
        (setf (laravel-request-parsed-body req) parsed)
        parsed))))

(defun laravel--lookup-plist-or-alist (data key)
  "Look up KEY (symbol, keyword, or string) in plist or alist DATA."
  (let* ((key-str (cond
                   ((keywordp key) (substring (symbol-name key) 1))
                   ((symbolp key) (symbol-name key))
                   (t key)))
         (kw (intern (concat ":" key-str)))
         (snake-kw (intern (concat ":" (replace-regexp-in-string "-" "_" key-str)))))
    (cond
     ((null data) nil)
     ;; Plist
     ((and (listp data) (keywordp (car data)))
      (or (plist-get data kw)
          (plist-get data snake-kw)))
     ;; Alist
     ((and (listp data) (consp (car data)))
      (cdr (or (assoc key-str data)
               (assoc (replace-regexp-in-string "-" "_" key-str) data)
               (assq (intern key-str) data))))
     (t nil))))

(defun laravel-request-input (key &optional default req)
  "Look up input KEY in REQ's body first, then query string, else DEFAULT."
  (let* ((r (laravel-request req))
         (body-val (laravel--lookup-plist-or-alist (laravel-request-parsed r) key))
         (query-val (and (null body-val)
                         (laravel--lookup-plist-or-alist (laravel-request-query r) key))))
    (cond
     ((eq body-val :json-false) nil)
     ((not (null body-val)) body-val)
     ((not (null query-val)) query-val)
     (t default))))

(defun laravel-request-query-param (key &optional default req)
  "Look up query parameter KEY in REQ, or return DEFAULT."
  (let ((val (laravel--lookup-plist-or-alist (laravel-request-query (laravel-request req)) key)))
    (if (null val) default val)))

(defun laravel-request-header (name &optional default req)
  "Look up HTTP header NAME (case-insensitive) in REQ, or return DEFAULT."
  (let* ((r (laravel-request req))
         (pair (assoc (downcase name) (laravel-request-headers r))))
    (if pair (cdr pair) default)))

(defun laravel-request-cookie (name &optional default req)
  "Look up cookie NAME in REQ, or return DEFAULT."
  (let* ((r (laravel-request req))
         (pair (assoc name (laravel-request-cookies r))))
    (if pair (cdr pair) default)))

(defun laravel-request-param (name &optional req)
  "Look up route parameter NAME (symbol or string) in REQ."
  (let* ((r (laravel-request req))
         (sym (if (symbolp name) name (intern name))))
    (cdr (assq sym (laravel-request-route-params r)))))

(defun laravel-request-wants-json-p (&optional req)
  "Return non-nil if REQ expects a JSON API response (excluding Inertia XHR)."
  (let* ((r (laravel-request req))
         (accept (downcase (or (laravel-request-header "accept" "" r) "")))
         (path (laravel-request-path r)))
    (and (not (laravel-request-inertia-p r))
         (or (string-match-p "application/json" accept)
             (string-prefix-p "/api" path)))))

(defun laravel-request-inertia-p (&optional req)
  "Return non-nil if REQ is an Inertia XHR visit."
  (let ((hdr (laravel-request-header "x-inertia" nil (laravel-request req))))
    (and hdr (member (downcase hdr) '("true" "1")))))

;;; Response structure & constructors

(cl-defstruct (laravel-response
               (:constructor laravel-make-response)
               (:copier nil))
  "Represents an outgoing HTTP response."
  (status 200)
  (headers nil)
  (cookies nil)
  (body ""))

(defun laravel-response-text (text &optional status headers)
  "Create a plain-text HTTP response with TEXT, STATUS, and HEADERS."
  (laravel-make-response
   :status (or status 200)
   :headers (append '(("Content-Type" . "text/plain; charset=utf-8")) headers)
   :body (or text "")))

(defun laravel-response-html (html &optional status headers)
  "Create an HTML HTTP response with HTML, STATUS, and HEADERS."
  (laravel-make-response
   :status (or status 200)
   :headers (append '(("Content-Type" . "text/html; charset=utf-8")) headers)
   :body (or html "")))

(defun laravel--normalize-for-json (val)
  "Convert Elisp plists, alists, and structs recursively for `json-serialize'."
  (cond
   ((eq val :json-false) :false)
   ((eq val t) t)
   ((null val) :null)
   ((stringp val) val)
   ((numberp val) val)
   ((symbolp val)
    (let ((name (symbol-name val)))
      (if (string-prefix-p ":" name)
          (substring name 1)
        name)))
   ((vectorp val)
    (vconcat (mapcar #'laravel--normalize-for-json val)))
   ((hash-table-p val)
    (let ((ht (make-hash-table :test 'equal)))
      (maphash (lambda (k v)
                 (puthash (if (symbolp k) (symbol-name k) (format "%s" k))
                          (laravel--normalize-for-json v)
                          ht))
               val)
      ht))
   ;; Plist
   ((and (listp val) (keywordp (car val)))
    (let ((ht (make-hash-table :test 'equal))
          (cur val))
      (while cur
        (let* ((k (car cur))
               (v (cadr cur))
               (kname (replace-regexp-in-string
                       "-" "_"
                       (if (keywordp k) (substring (symbol-name k) 1) (format "%s" k)))))
          (puthash kname (laravel--normalize-for-json v) ht))
        (setq cur (cddr cur)))
      ht))
   ;; Alist with string/non-keyword-symbol keys (never treat list of plists as alist)
   ((and (listp val) (consp (car val))
         (or (stringp (caar val))
             (and (symbolp (caar val)) (not (keywordp (caar val))))))
    (let ((ht (make-hash-table :test 'equal)))
      (dolist (pair val)
        (let ((kname (if (symbolp (car pair))
                         (replace-regexp-in-string "-" "_" (symbol-name (car pair)))
                       (car pair))))
          (puthash kname (laravel--normalize-for-json (cdr pair)) ht)))
      ht))
   ;; Plain list -> JSON array (vector)
   ((listp val)
    (vconcat (mapcar #'laravel--normalize-for-json val)))
   (t (format "%s" val))))

(defvar laravel-json-preprocessor nil
  "Optional function `(fn data)' invoked before JSON normalization.")
(defun laravel-json-encode (data)
  "Serialize Elisp DATA (plist, alist, list, hash-table) to a JSON string."
  (let ((prepared (if laravel-json-preprocessor
                      (funcall laravel-json-preprocessor data)
                    data)))
    (json-serialize (laravel--normalize-for-json prepared))))

(defun laravel-response-json (data &optional status headers)
  "Create a JSON HTTP response from DATA with STATUS and HEADERS."
  (laravel-make-response
   :status (or status 200)
   :headers (append '(("Content-Type" . "application/json; charset=utf-8")) headers)
   :body (if (stringp data) data (laravel-json-encode data))))

(defun laravel-redirect (url &optional status)
  "Create an HTTP redirect response to URL with STATUS (default 302)."
  (laravel-make-response
   :status (or status 302)
   :headers `(("Location" . ,url)
              ("Content-Type" . "text/html; charset=utf-8"))
   :body (format "Redirecting to %s" url)))

(defun laravel-redirect-back (&optional fallback)
  "Redirect back to the Referer header or FALLBACK (default \"/\")."
  (let* ((req laravel-current-request)
         (referer (and req (laravel-request-header "referer" nil req))))
    (laravel-redirect (or referer fallback "/"))))

(defun laravel-response-with-header (res name value)
  "Set header NAME to VALUE on RES and return RES."
  (let ((filtered (cl-remove-if (lambda (kv) (string= (downcase (car kv)) (downcase name)))
                                (laravel-response-headers res))))
    (setf (laravel-response-headers res)
          (append filtered (list (cons name value))))
    res))

(defun laravel-response-with-cookie (res name value &rest attrs)
  "Attach a Set-Cookie entry for NAME=VALUE with ATTRS to RES."
  (push (append (list :name name :value value) attrs)
        (laravel-response-cookies res))
  res)

(defvar laravel-response-coercers nil
  "List of (PREDICATE . FN) hooks to coerce custom structs to `laravel-response'.")

(defun laravel-coerce-response (value)
  "Coerce handler return VALUE into a `laravel-response'."
  (cond
   ((laravel-response-p value) value)
   ((cl-loop for (pred . fn) in laravel-response-coercers
             when (funcall pred value)
             return (funcall fn value)))
   ((stringp value)
    (if (string-match-p "\\`[ \t\n]*<" value)
        (laravel-response-html value)
      (laravel-response-text value)))
   ((null value)
    (laravel-make-response :status 204 :body ""))
   ((or (listp value) (vectorp value) (hash-table-p value))
    (laravel-response-json value))
   (t (laravel-response-text (format "%s" value)))))

;;; HTTP/1.1 Wire Format

(defconst laravel--http-status-reasons
  '((200 . "OK")
    (201 . "Created")
    (204 . "No Content")
    (301 . "Moved Permanently")
    (302 . "Found")
    (303 . "See Other")
    (304 . "Not Modified")
    (400 . "Bad Request")
    (401 . "Unauthorized")
    (403 . "Forbidden")
    (404 . "Not Found")
    (405 . "Method Not Allowed")
    (409 . "Conflict")
    (419 . "Page Expired")
    (422 . "Unprocessable Entity")
    (429 . "Too Many Requests")
    (500 . "Internal Server Error")
    (503 . "Service Unavailable"))
  "Standard HTTP reason phrases.")

(defun laravel--format-set-cookie (cookie)
  "Format COOKIE plist into a Set-Cookie header value."
  (let* ((name (plist-get cookie :name))
         (value (url-hexify-string (or (plist-get cookie :value) "")))
         (path (or (plist-get cookie :path) "/"))
         (max-age (plist-get cookie :max-age))
         (http-only (if (plist-member cookie :http-only)
                        (plist-get cookie :http-only)
                      t))
         (same-site (or (plist-get cookie :same-site) "Lax"))
         (parts (list (format "%s=%s" name value)
                      (format "Path=%s" path)
                      (format "SameSite=%s" same-site))))
    (when max-age
      (setq parts (append parts (list (format "Max-Age=%d" max-age)))))
    (when http-only
      (setq parts (append parts (list "HttpOnly"))))
    (string-join parts "; ")))

(defconst laravel--mime-types
  '(("html" . "text/html; charset=utf-8")
    ("htm"  . "text/html; charset=utf-8")
    ("css"  . "text/css; charset=utf-8")
    ("js"   . "application/javascript; charset=utf-8")
    ("mjs"  . "application/javascript; charset=utf-8")
    ("json" . "application/json; charset=utf-8")
    ("svg"  . "image/svg+xml")
    ("png"  . "image/png")
    ("jpg"  . "image/jpeg")
    ("jpeg" . "image/jpeg")
    ("webp" . "image/webp")
    ("ico"  . "image/x-icon")
    ("txt"  . "text/plain; charset=utf-8")
    ("woff2" . "font/woff2"))
  "MIME type mapping by file extension.")

(defun laravel-serve-static (req &optional public-dir)
  "Serve a static file from PUBLIC-DIR for GET/HEAD REQ, or return nil."
  (when (memq (laravel-request-method req) '(GET HEAD))
    (let* ((dir (file-name-as-directory
                 (expand-file-name (or public-dir (laravel-path "public")))))
           (rel (string-remove-prefix "/" (laravel-request-path req))))
      (when (and (not (string-empty-p rel))
                 (not (string-match-p "\\.\\." rel))
                 (file-directory-p dir))
        (let* ((candidate (expand-file-name rel dir))
               (real-dir (file-truename dir))
               (real-file (and (file-regular-p candidate) (file-truename candidate))))
          (when (and real-file
                     (file-readable-p real-file)
                     (file-in-directory-p real-file real-dir))
            (let* ((ext (downcase (or (file-name-extension real-file) "")))
                   (mime (or (cdr (assoc ext laravel--mime-types))
                             "application/octet-stream"))
                   (bytes (with-temp-buffer
                            (set-buffer-multibyte nil)
                            (insert-file-contents-literally real-file)
                            (buffer-string))))
              (laravel-make-response
               :status 200
               :headers `(("Content-Type" . ,mime)
                          ("Cache-Control" . "public, max-age=3600"))
               :body bytes))))))))

(defun laravel-format-http-response (res)
  "Serialize `laravel-response' RES into a raw HTTP/1.1 unibyte wire string."
  (let* ((status (laravel-response-status res))
         (reason (or (cdr (assq status laravel--http-status-reasons)) "OK"))
         (raw-body (or (laravel-response-body res) ""))
         (body-bytes (if (multibyte-string-p raw-body)
                         (encode-coding-string raw-body 'utf-8)
                       raw-body))
         (headers (cl-remove-if (lambda (kv)
                                  (member (downcase (car kv)) '("content-length" "connection")))
                                (laravel-response-headers res)))
         (lines (list (format "HTTP/1.1 %d %s" status reason))))
    (dolist (kv headers)
      (push (format "%s: %s" (car kv) (cdr kv)) lines))
    (dolist (cookie (laravel-response-cookies res))
      (push (format "Set-Cookie: %s" (laravel--format-set-cookie cookie)) lines))
    (push (format "Content-Length: %d" (length body-bytes)) lines)
    (push "Connection: close" lines)
    (let ((head (encode-coding-string
                 (concat (string-join (nreverse lines) "\r\n") "\r\n\r\n")
                 'utf-8)))
      (concat head body-bytes))))

(defun laravel-parse-http-request (raw-bytes &optional remote-addr)
  "Parse RAW-BYTES HTTP/1.1 message into `laravel-request', or nil if incomplete."
  (let ((sep (string-match "\r\n\r\n" raw-bytes)))
    (when sep
      (let* ((head-str (substring raw-bytes 0 sep))
             (rest (substring raw-bytes (+ sep 4)))
             (lines (split-string head-str "\r\n"))
             (request-line (car lines)))
        (when (string-match "\\`\\([A-Z]+\\) \\([^ ]+\\) HTTP/[0-9.]+\\'" request-line)
          (let* ((method (intern (match-string 1 request-line)))
                 (target (match-string 2 request-line))
                 (qpos (string-match "\\?" target))
                 (path (url-unhex-string (if qpos (substring target 0 qpos) target)))
                 (qs (if qpos (substring target (1+ qpos)) ""))
                 (headers nil)
                 (content-length 0))
            (dolist (line (cdr lines))
              (when (string-match "\\`\\([^:]+\\):\\(.*\\)\\'" line)
                (let ((k (downcase (string-trim (match-string 1 line))))
                      (v (string-trim (match-string 2 line))))
                  (push (cons k v) headers)
                  (when (string= k "content-length")
                    (setq content-length (string-to-number v))))))
            (when (>= (length rest) content-length)
              (let ((body (decode-coding-string (substring rest 0 content-length) 'utf-8)))
                (laravel-make-request
                 :method method
                 :path (if (string-empty-p path) "/" path)
                 :query (laravel-parse-query-string qs)
                 :headers (nreverse headers)
                 :body body
                 :remote-addr (or remote-addr "127.0.0.1"))))))))))

;;; Native Emacs HTTP Server (`make-network-process')

(defvar laravel-server-process nil
  "Active HTTP server network process.")

(defvar laravel-server-dispatcher nil
  "Function `(fn app req)' called by server to produce `laravel-response'.")

(defvar laravel-ws-upgrade-hook nil
  "Function `(fn client app req leftover)' handling WebSocket upgrades.")

(defvar laravel-ws-frame-hook nil
  "Function `(fn client chunk)' handling incoming WebSocket frame bytes.")

(defvar laravel-ws-close-hook nil
  "Function `(fn client)' called when a WebSocket client disconnects.")

(defun laravel-stop-server ()
  "Stop the running `laravel-server-process' if active."
  (interactive)
  (when (and laravel-server-process (process-live-p laravel-server-process))
    (delete-process laravel-server-process)
    (setq laravel-server-process nil)
    (laravel-log 'info "Laravel HTTP server stopped")))

(cl-defun laravel-serve (&key (host "127.0.0.1") (port 8000) app (blocking nil))
  "Start an HTTP server on HOST:PORT serving APP.
When BLOCKING is non-nil (e.g. CLI batch mode), pump the Emacs event loop."
  (let ((target-app (laravel-app app)))
    (laravel-stop-server)
    (let ((proc
           (make-network-process
            :name "laravel-http-server"
            :buffer nil
            :family 'ipv4
            :host host
            :service port
            :server t
            :noquery t
            :reuseaddr t
            :coding 'binary
            :filter-multibyte nil
            :log (lambda (_server client _message)
                   (set-process-coding-system client 'binary 'binary)
                   (process-put client 'laravel-buffer "")
                   (process-put client 'laravel-app target-app))
            :sentinel (lambda (client _event)
                        (when (and (process-get client 'laravel-ws-active)
                                   laravel-ws-close-hook
                                   (not (process-live-p client)))
                          (funcall laravel-ws-close-hook client)))
            :filter (lambda (client chunk)
                      (if (process-get client 'laravel-ws-active)
                          (when laravel-ws-frame-hook
                            (funcall laravel-ws-frame-hook client chunk))
                        (let ((buf (concat (or (process-get client 'laravel-buffer) "") chunk)))
                          (process-put client 'laravel-buffer buf)
                          (when-let* ((req (laravel-parse-http-request
                                            buf
                                            (format "%s" (or (process-contact client :remote) "127.0.0.1")))))
                            (let ((a (or (process-get client 'laravel-app) target-app))
                                  (upgrade (downcase (or (laravel-request-header "upgrade" "" req) ""))))
                              (if (and laravel-ws-upgrade-hook (string= upgrade "websocket"))
                                  (let* ((sep (string-match "\r\n\r\n" buf))
                                         (leftover (if sep (substring buf (+ sep 4)) "")))
                                    (process-put client 'laravel-buffer "")
                                    (funcall laravel-ws-upgrade-hook client a req leftover))
                                (let* ((res (condition-case err
                                                (if laravel-server-dispatcher
                                                    (funcall laravel-server-dispatcher a req)
                                                  (laravel-response-text "No dispatcher configured" 500))
                                              (error
                                               (laravel-response-text
                                                (format "Internal Server Error: %S" err) 500))))
                                       (wire (laravel-format-http-response res)))
                                  (when (process-live-p client)
                                    (process-send-string client wire)
                                    (delete-process client))))))))))))
      (setq laravel-server-process proc)
      (let ((actual-port (cadr (process-contact proc))))
        (laravel-log 'info "Laravel development server started on http://%s:%s" host actual-port)
        (when blocking
          (while (process-live-p proc)
            (accept-process-output nil 0.1)))
        proc))))

(provide 'laravel-http)
;;; laravel-http.el ends here
