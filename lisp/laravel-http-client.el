;;; laravel-http-client.el --- Outgoing HTTP client with retries and Http::fake -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Friends of Emacs-PHP development
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Provides an expressive outgoing HTTP client built on Emacs `url.el'
;; supporting JSON/form payloads, Bearer/Basic auth, query params, timeouts,
;; retries, and first-class test faking (`laravel-fake-http',
;; `laravel-fake-http-sequence', `laravel-prevent-stray-requests').

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'url)
(require 'url-util)
(require 'json)
(require 'laravel-core)
(require 'laravel-http)
(require 'laravel-routing)

(defvar url-http-end-of-headers)

(define-error 'laravel-http-client-error
              "Laravel outgoing HTTP client error"
              'laravel-error)

(cl-defstruct (laravel-client-request
               (:constructor laravel-make-client-request)
               (:copier nil))
  "Represents an outgoing HTTP client request."
  (method 'GET)
  (url "")
  (headers nil)
  (body nil)
  (data nil))

(cl-defstruct (laravel-client-response
               (:constructor laravel-make-client-response)
               (:copier nil))
  "Represents an outgoing HTTP client response."
  (status 200)
  (headers nil)
  (body "")
  (url ""))

(defun laravel-client-response-ok-p (res)
  "Return non-nil if RES has a 2xx status code."
  (let ((s (laravel-client-response-status res)))
    (and (>= s 200) (< s 300))))

(defun laravel-client-response-redirect-p (res)
  "Return non-nil if RES has a 3xx status code."
  (let ((s (laravel-client-response-status res)))
    (and (>= s 300) (< s 400))))

(defun laravel-client-response-client-error-p (res)
  "Return non-nil if RES has a 4xx status code."
  (let ((s (laravel-client-response-status res)))
    (and (>= s 400) (< s 500))))

(defun laravel-client-response-server-error-p (res)
  "Return non-nil if RES has a 5xx status code."
  (>= (laravel-client-response-status res) 500))

(defun laravel-client-response-failed-p (res)
  "Return non-nil if RES has a 4xx or 5xx status code."
  (>= (laravel-client-response-status res) 400))

(defun laravel-client-response-header (res name &optional default)
  "Look up case-insensitive header NAME on RES, or return DEFAULT."
  (let ((pair (assoc (downcase name) (laravel-client-response-headers res))))
    (if pair (cdr pair) default)))

(defun laravel-client-response-json (res)
  "Decode RES body from JSON into a plist/list."
  (let ((raw (laravel-client-response-body res)))
    (if (or (null raw) (string-empty-p (string-trim raw)))
        nil
      (json-parse-string raw :object-type 'plist :array-type 'list
                         :null-object nil :false-object :json-false))))

(defun laravel-client-response-throw (res)
  "Signal `laravel-http-client-error' if RES failed (4xx/5xx), else return RES."
  (when (laravel-client-response-failed-p res)
    (signal 'laravel-http-client-error
            (list (laravel-client-response-status res)
                  (laravel-client-response-url res)
                  (laravel-client-response-body res))))
  res)

;;; Fake Helpers (`Http::fake')

(defun laravel-fake-http-response (&optional body status headers)
  "Build a fake `laravel-client-response' with BODY, STATUS (200), and HEADERS.
Non-string BODY values are automatically serialized as JSON."
  (let* ((st (or status 200))
         (is-json (and (not (null body)) (not (stringp body))))
         (raw (cond
               ((null body) "")
               ((stringp body) body)
               (t (laravel-json-encode body))))
         (hdrs (mapcar (lambda (kv) (cons (downcase (car kv)) (cdr kv))) headers)))
    (when (and is-json (not (assoc "content-type" hdrs)))
      (push '("content-type" . "application/json") hdrs))
    (laravel-make-client-response :status st :headers hdrs :body raw)))

(defun laravel-fake-http-sequence (responses)
  "Create a stateful stub handler returning RESPONSES in sequence."
  (let ((queue (copy-sequence responses))
        (fallback (or (car (last responses)) (laravel-fake-http-response nil 200))))
    (lambda (req)
      (let ((next (if queue (pop queue) fallback)))
        (let ((r (if (laravel-client-response-p next)
                     (laravel-make-client-response
                      :status (laravel-client-response-status next)
                      :headers (laravel-client-response-headers next)
                      :body (laravel-client-response-body next)
                      :url (laravel-client-request-url req))
                   (funcall next req))))
          r)))))

(defun laravel--wildcard-to-regexp (pattern)
  "Convert wildcard URL PATTERN (supporting `*') into an anchored regexp."
  (concat "\\`"
          (mapconcat #'regexp-quote (split-string pattern "*") ".*")
          "\\'"))

(defun laravel-fake-http (&optional stubs app)
  "Intercept outgoing HTTP calls on APP using STUBS alist `(PATTERN . HANDLER)'.
When STUBS is nil, stubs `*` with an empty 200 OK response."
  (let* ((a (laravel-app app))
         (existing (gethash 'http (laravel-app-fakes a)))
         (norm-stubs (or stubs `(("*" . ,(laravel-fake-http-response '(:ok t) 200)))))
         (state (list :stubs (append (and (listp existing) (plist-get existing :stubs))
                                     norm-stubs)
                      :prevent-stray (and (listp existing) (plist-get existing :prevent-stray))
                      :recorded (and (listp existing) (plist-get existing :recorded)))))
    (puthash 'http state (laravel-app-fakes a))
    state))

(defun laravel-prevent-stray-requests (&optional prevent app)
  "Block unstubbed outgoing HTTP requests on APP when PREVENT is non-nil."
  (let* ((a (laravel-app app))
         (flag (if (null prevent) t prevent))
         (existing (gethash 'http (laravel-app-fakes a)))
         (state (list :stubs (and (listp existing) (plist-get existing :stubs))
                      :prevent-stray flag
                      :recorded (and (listp existing) (plist-get existing :recorded)))))
    (puthash 'http state (laravel-app-fakes a))
    state))

(defun laravel--dispatch-fake-http (state req)
  "Match REQ against fake HTTP STATE, returning response or `:unmatched'."
  (let* ((url (laravel-client-request-url req))
         (matched (cl-find-if
                   (lambda (pair)
                     (string-match-p (laravel--wildcard-to-regexp (car pair)) url))
                   (plist-get state :stubs))))
    (cond
     (matched
      (let* ((spec (cdr matched))
             (raw-res (cond
                       ((functionp spec) (funcall spec req))
                       ((laravel-client-response-p spec) spec)
                       ((integerp spec) (laravel-fake-http-response nil spec))
                       (t (laravel-fake-http-response spec 200))))
             (res (laravel-make-client-response
                   :status (laravel-client-response-status raw-res)
                   :headers (laravel-client-response-headers raw-res)
                   :body (laravel-client-response-body raw-res)
                   :url url)))
        (plist-put state :recorded
                   (append (plist-get state :recorded) (list (cons req res))))
        res))
     ((plist-get state :prevent-stray)
      (signal 'laravel-http-client-error
              (list 0 url (format "Stray HTTP request blocked: %s %s"
                                  (laravel-client-request-method req) url))))
     (t :unmatched))))

;;; Transport Execution (`url.el')

(defun laravel--parse-url-buffer (buf final-url)
  "Parse raw HTTP response buffer BUF from `url-retrieve-synchronously'."
  (with-current-buffer buf
    (goto-char (point-min))
    (let ((status 200)
          (headers nil)
          (body ""))
      (when (re-search-forward "\\`HTTP/[0-9.]+ +\\([0-9]+\\)" (line-end-position) t)
        (setq status (string-to-number (match-string 1))))
      (forward-line 1)
      (let ((hdr-end (or (and (boundp 'url-http-end-of-headers)
                              url-http-end-of-headers)
                         (save-excursion
                           (if (re-search-forward "\r?\n\r?\n" nil t)
                               (match-beginning 0)
                             (point-max))))))
        (while (< (point) hdr-end)
          (when (looking-at "\\([^:\r\n]+\\):[ \t]*\\([^\r\n]*\\)")
            (push (cons (downcase (string-trim (match-string 1)))
                        (string-trim (match-string 2)))
                  headers))
          (forward-line 1))
        (goto-char hdr-end)
        (when (looking-at "\r?\n\r?\n")
          (goto-char (match-end 0)))
        (setq body (decode-coding-string
                    (buffer-substring-no-properties (point) (point-max))
                    'utf-8)))
      (laravel-make-client-response
       :status status
       :headers (nreverse headers)
       :body body
       :url final-url))))

(defun laravel--send-via-url-el (req timeout)
  "Execute `laravel-client-request' REQ over network using `url.el'."
  (let* ((url-request-method (symbol-name (laravel-client-request-method req)))
         (url-request-extra-headers (laravel-client-request-headers req))
         (raw-body (laravel-client-request-body req))
         (url-request-data (and raw-body (encode-coding-string raw-body 'utf-8)))
         (buf (url-retrieve-synchronously
               (laravel-client-request-url req) t nil (or timeout 15))))
    (unless buf
      (signal 'laravel-http-client-error
              (list 0 (laravel-client-request-url req) "HTTP request timed out or failed")))
    (unwind-protect
        (laravel--parse-url-buffer buf (laravel-client-request-url req))
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

(defun laravel-http-send (method url &rest opts)
  "Send an outgoing HTTP request with METHOD and URL using keyword OPTS.
Options: `:headers', `:bearer', `:basic-auth', `:query', `:json', `:form',
`:body', `:timeout', `:retries', `:retry-delay', `:throw'."
  (let* ((m (if (symbolp method) method (intern (upcase method))))
         (q-alist (laravel--params-to-alist (plist-get opts :query)))
         (full-url (if q-alist
                       (concat url
                               (if (string-match-p "\\?" url) "&" "?")
                               (laravel--format-query-string q-alist))
                     url))
         (hdrs (copy-sequence (plist-get opts :headers)))
         (has-json (plist-member opts :json))
         (json-data (plist-get opts :json))
         (form-data (plist-get opts :form))
         (body (plist-get opts :body))
         (bearer (plist-get opts :bearer))
         (basic (plist-get opts :basic-auth))
         (timeout (or (plist-get opts :timeout) 15))
         (retries (or (plist-get opts :retries) 0))
         (retry-delay (or (plist-get opts :retry-delay) 0))
         (throw-p (plist-get opts :throw)))
    (when bearer
      (push (cons "Authorization" (concat "Bearer " bearer)) hdrs))
    (when basic
      (let ((b64 (base64-encode-string
                  (encode-coding-string (format "%s:%s" (car basic) (cdr basic)) 'utf-8)
                  t)))
        (push (cons "Authorization" (concat "Basic " b64)) hdrs)))
    (cond
     (has-json
      (setq body (laravel-json-encode json-data))
      (unless (assoc-string "Content-Type" hdrs t)
        (push '("Content-Type" . "application/json") hdrs))
      (unless (assoc-string "Accept" hdrs t)
        (push '("Accept" . "application/json") hdrs)))
     (form-data
      (setq body (laravel--format-query-string (laravel--params-to-alist form-data)))
      (unless (assoc-string "Content-Type" hdrs t)
        (push '("Content-Type" . "application/x-www-form-urlencoded") hdrs))))
    (let ((req (laravel-make-client-request
                :method m
                :url full-url
                :headers hdrs
                :body body
                :data (or json-data form-data)))
          (attempt 0)
          (res nil))
      (while (null res)
        (setq attempt (1+ attempt))
        (condition-case err
            (let* ((fake-state (and laravel-current-app
                                    (gethash 'http (laravel-app-fakes laravel-current-app))))
                   (faked (and (consp fake-state)
                               (laravel--dispatch-fake-http fake-state req)))
                   (candidate (if (and faked (not (eq faked :unmatched)))
                                  faked
                                (laravel--send-via-url-el req timeout))))
              (if (and (<= attempt retries)
                       (or (= (laravel-client-response-status candidate) 429)
                           (laravel-client-response-server-error-p candidate)))
                  (when (> retry-delay 0) (sleep-for retry-delay))
                (setq res candidate)))
          (laravel-http-client-error
           (if (and (<= attempt retries)
                    (not (string-prefix-p "Stray HTTP request" (or (nth 3 err) ""))))
               (when (> retry-delay 0) (sleep-for retry-delay))
             (signal (car err) (cdr err))))))
      (when throw-p
        (laravel-client-response-throw res))
      res)))

(defun laravel-http-get (url &rest opts)
  "Send an outgoing HTTP GET request to URL with OPTS."
  (apply #'laravel-http-send 'GET url opts))

(defun laravel-http-post (url &rest opts)
  "Send an outgoing HTTP POST request to URL with OPTS."
  (apply #'laravel-http-send 'POST url opts))

(defun laravel-http-put (url &rest opts)
  "Send an outgoing HTTP PUT request to URL with OPTS."
  (apply #'laravel-http-send 'PUT url opts))

(defun laravel-http-patch (url &rest opts)
  "Send an outgoing HTTP PATCH request to URL with OPTS."
  (apply #'laravel-http-send 'PATCH url opts))

(defun laravel-http-delete (url &rest opts)
  "Send an outgoing HTTP DELETE request to URL with OPTS."
  (apply #'laravel-http-send 'DELETE url opts))

(provide 'laravel-http-client)
;;; laravel-http-client.el ends here
