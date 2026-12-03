;;; laravel-cache.el --- In-memory and SQLite cache store -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Friends of Emacs-PHP development
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Provides TTL-aware caching (`laravel-cache-get', `laravel-cache-put',
;; `laravel-cache-remember', `laravel-cache-forget', `laravel-cache-flush')
;; using `laravel-now-unix' so tests can expire entries with `laravel-travel'.

;;; Code:

(require 'laravel-core)
(require 'laravel-db)

(defun laravel-cache-get (key &optional default app)
  "Retrieve cached value for KEY from APP, or DEFAULT if missing/expired."
  (let* ((a (laravel-app app))
         (k (format "%s" key))
         (now (laravel-now-unix)))
    (pcase (laravel-app-cache-driver a)
      ('database
       (let ((row (car (laravel-db-select
                        "SELECT value, expiration FROM cache WHERE key = ?"
                        (list k) a))))
         (if (or (null row)
                 (and (plist-get row :expiration)
                      (<= (plist-get row :expiration) now)))
             (progn
               (when row
                 (laravel-db-execute "DELETE FROM cache WHERE key = ?" (list k) a))
               default)
           (car (read-from-string (plist-get row :value))))))
      (_
       (let ((entry (gethash k (laravel-app-cache-store a))))
         (if (or (null entry)
                 (and (cdr entry) (<= (cdr entry) now)))
             (progn
               (when entry (remhash k (laravel-app-cache-store a)))
               default)
           (car entry)))))))

(defun laravel-cache-put (key value &optional ttl-seconds app)
  "Store KEY=VALUE in APP's cache with optional TTL-SECONDS."
  (let* ((a (laravel-app app))
         (k (format "%s" key))
         (exp (when ttl-seconds (+ (laravel-now-unix) ttl-seconds))))
    (pcase (laravel-app-cache-driver a)
      ('database
       (let ((serialized (prin1-to-string value)))
         (laravel-db-execute
          "INSERT INTO cache (key, value, expiration) VALUES (?, ?, ?)
           ON CONFLICT(key) DO UPDATE SET value = excluded.value, expiration = excluded.expiration"
          (list k serialized (or exp (+ (laravel-now-unix) 315360000)))
          a)))
      (_
       (puthash k (cons value exp) (laravel-app-cache-store a))))
    value))

(defun laravel-cache-remember (key ttl-seconds fn &optional app)
  "Return cached KEY if present, otherwise compute via FN, store for TTL-SECONDS, and return."
  (let ((sentinel :laravel-cache-miss)
        (val (laravel-cache-get key :laravel-cache-miss app)))
    (if (not (eq val sentinel))
        val
      (let ((computed (funcall fn)))
        (laravel-cache-put key computed ttl-seconds app)
        computed))))

(defun laravel-cache-forget (key &optional app)
  "Delete KEY from APP's cache."
  (let ((a (laravel-app app))
        (k (format "%s" key)))
    (if (eq (laravel-app-cache-driver a) 'database)
        (laravel-db-execute "DELETE FROM cache WHERE key = ?" (list k) a)
      (remhash k (laravel-app-cache-store a)))))

(defun laravel-cache-flush (&optional app)
  "Clear all entries in APP's cache."
  (let ((a (laravel-app app)))
    (if (eq (laravel-app-cache-driver a) 'database)
        (laravel-db-execute "DELETE FROM cache" nil a)
      (clrhash (laravel-app-cache-store a)))))

(provide 'laravel-cache)
;;; laravel-cache.el ends here
