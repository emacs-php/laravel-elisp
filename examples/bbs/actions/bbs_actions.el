;;; bbs_actions.el --- Domain logic for 2ch-style BBS (trip, daily ID, age/sage) -*- lexical-binding: t; -*-

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'gnutls)
(require 'laravel-core)
(require 'laravel-crypt)
(require 'laravel-db)
(require 'laravel-model)
(require 'laravel-view)

(defconst bbs-max-responses 1000
  "Maximum responses allowed per thread (2ch 1000-res cap).")

(defun bbs-parse-name-and-trip (raw-name default-name)
  "Split RAW-NAME on `#' into `(DISPLAY-NAME . TRIP-OR-NIL)'."
  (let* ((trimmed (string-trim (or raw-name "")))
         (hash-pos (string-match "#" trimmed)))
    (if (null hash-pos)
        (cons (if (string-empty-p trimmed) default-name trimmed) nil)
      (let* ((left (string-trim (substring trimmed 0 hash-pos)))
             (secret (substring trimmed (1+ hash-pos)))
             (display (if (string-empty-p left) default-name left))
             (digest (gnutls-hash-mac 'SHA256
                                      (encode-coding-string (laravel--app-secret) 'utf-8)
                                      (encode-coding-string secret 'utf-8)))
             (b64 (replace-regexp-in-string "[+/=]" "." (base64-encode-string digest t)))
             (trip (if (string-empty-p secret) nil (substring b64 0 (min 10 (length b64))))))
        (cons display trip)))))

(defun bbs-daily-author-id (board-slug remote-addr)
  "Generate a daily rotating 8-char ID for REMOTE-ADDR on BOARD-SLUG."
  (let* ((day (format-time-string "%Y-%m-%d" (laravel-now) t))
         (seed (format "%s|%s|%s" day (or board-slug "") (or remote-addr "127.0.0.1")))
         (digest (gnutls-hash-mac 'SHA256
                                  (encode-coding-string (laravel--app-secret) 'utf-8)
                                  (encode-coding-string seed 'utf-8)))
         (b64 (replace-regexp-in-string "[+/=]" "" (base64-encode-string digest t))))
    (substring b64 0 (min 8 (length b64)))))

(defun bbs-sage-p (email)
  "Return non-nil if EMAIL contains `sage' (case-insensitive)."
  (and (stringp email)
       (string-match-p "sage" (downcase email))))

(defun bbs-format-body-html (raw-body)
  "Escape RAW-BODY safely and convert `>>N' anchors and newlines to HTML."
  (save-match-data
    (let* ((escaped (laravel-html-escape (or raw-body "")))
           (linked (replace-regexp-in-string
                    "&gt;&gt;\\([0-9]+\\)"
                    "<a class=\"anchor\" href=\"#res-\\1\">&gt;&gt;\\1</a>"
                    escaped t))
           (with-br (replace-regexp-in-string "\r?\n" "<br>\n" linked t t)))
      with-br)))

(defun bbs-create-thread (board title name email body remote-addr)
  "Create a new thread in BOARD along with response #1 inside a transaction."
  (let* ((default-name (or (plist-get board :default_name) "名無しさん@お腹いっぱい。"))
         (parsed (bbs-parse-name-and-trip name default-name))
         (author-id (bbs-daily-author-id (plist-get board :slug) remote-addr))
         (now (laravel-now-sql)))
    (laravel-db-transaction
     (lambda ()
       (let ((th (thread-create
                  (list :board_id (plist-get board :id)
                        :title (string-trim title)
                        :res_count 1
                        :bumped_at now
                        :locked 0))))
         (bbs-post-create
          (list :thread_id (plist-get th :id)
                :res_number 1
                :name (car parsed)
                :trip (cdr parsed)
                :email (string-trim (or email ""))
                :author_id author-id
                :body body))
         th)))))

(defun bbs-post-reply (board thread name email body remote-addr)
  "Append a reply to THREAD in BOARD, bumping `bumped_at' unless `sage'."
  (let ((current-count (or (plist-get thread :res_count) 0)))
    (when (or (= (or (plist-get thread :locked) 0) 1)
              (>= current-count bbs-max-responses))
      (signal 'laravel-validation-error
              (list 422
                    '(("body" "このスレッドは1000を超えました。新しいスレッドを立ててください。"))
                    nil)))
    (let* ((default-name (or (plist-get board :default_name) "名無しさん@お腹いっぱい。"))
           (parsed (bbs-parse-name-and-trip name default-name))
           (author-id (bbs-daily-author-id (plist-get board :slug) remote-addr))
           (sage-p (bbs-sage-p email))
           (now (laravel-now-sql)))
      (laravel-db-transaction
       (lambda ()
         (let* ((next-num (1+ current-count))
                (post (bbs-post-create
                       (list :thread_id (plist-get thread :id)
                             :res_number next-num
                             :name (car parsed)
                             :trip (cdr parsed)
                             :email (string-trim (or email ""))
                             :author_id author-id
                             :body body)))
                (update-attrs (list :res_count next-num)))
           (unless sage-p
             (setq update-attrs (plist-put update-attrs :bumped_at now)))
           (when (>= next-num bbs-max-responses)
             (setq update-attrs (plist-put update-attrs :locked 1)))
           (thread-update thread update-attrs)
           (list :post post :sage sage-p :res_number next-num)))))))

(defun bbs-parse-range (range-str posts)
  "Slice POSTS list according to 2ch RANGE-STR (`all', `l50', `1-20', or `5')."
  (let ((r (string-trim (or range-str "all"))))
    (cond
     ((or (string-empty-p r) (string= r "all")) posts)
     ;; Latest N responses (l50), always keeping >>1 if possible or exact last N
     ((string-match "\\`l\\([0-9]+\\)\\'" r)
      (let* ((n (max 1 (string-to-number (match-string 1 r))))
             (total (length posts)))
        (if (<= total n) posts (nthcdr (- total n) posts))))
     ((string-match "\\`\\([0-9]+\\)-\\([0-9]+\\)\\'" r)
      (let ((from (string-to-number (match-string 1 r)))
            (to (string-to-number (match-string 2 r))))
        (cl-remove-if-not (lambda (p)
                            (let ((num (plist-get p :res_number)))
                              (and (>= num from) (<= num to))))
                          posts)))
     ((string-match "\\`\\([0-9]+\\)\\'" r)
      (let ((target (string-to-number (match-string 1 r))))
        (cl-remove-if-not (lambda (p) (= (plist-get p :res_number) target)) posts)))
     (t posts))))

(provide 'bbs-actions)
;;; bbs_actions.el ends here
