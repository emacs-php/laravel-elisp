;;; laravel-storage.el --- Local and public file storage disks -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Friends of Emacs-PHP development
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Provides disk-based file storage (`laravel-storage-put',
;; `laravel-storage-store-uploaded', `laravel-storage-get',
;; `laravel-storage-exists-p', `laravel-storage-delete', `laravel-storage-url')
;; with safe binary I/O, path-traversal guards, and test disk faking.

;;; Code:

(require 'subr-x)
(require 'laravel-core)
(require 'laravel-crypt)
(require 'laravel-http)

(defun laravel-storage-root (&optional disk app)
  "Return the root directory for storage DISK (`public' or `local') on APP."
  (let* ((a (laravel-app app))
         (d (or disk 'local))
         (fake-dir (gethash 'storage (laravel-app-fakes a)))
         (sub (pcase d
                ('public "public")
                (_ "private"))))
    (if (stringp fake-dir)
        (expand-file-name sub fake-dir)
      (laravel-path (format "storage/app/%s" sub) a))))

(defun laravel--storage-resolve (rel-path &optional disk app)
  "Resolve REL-PATH safely inside DISK's root on APP."
  (let* ((root (file-name-as-directory (expand-file-name (laravel-storage-root disk app))))
         (clean (string-remove-prefix "/" (or rel-path ""))))
    (when (or (string-empty-p clean) (string-match-p "\\.\\." clean))
      (signal 'laravel-error (list (format "Unsafe storage path: %S" rel-path))))
    (expand-file-name clean root)))

(defun laravel-storage-put (rel-path contents &optional disk app)
  "Write binary or UTF-8 CONTENTS to REL-PATH on DISK for APP."
  (let* ((abs (laravel--storage-resolve rel-path disk app))
         (bytes (if (multibyte-string-p contents)
                    (encode-coding-string contents 'utf-8)
                  (or contents ""))))
    (make-directory (file-name-directory abs) t)
    (let ((coding-system-for-write 'binary))
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (insert bytes)
        (write-region (point-min) (point-max) abs nil 'silent)))
    rel-path))

(defun laravel-storage-store-uploaded (file &optional dir disk app)
  "Store `laravel-uploaded-file' FILE under DIR on DISK, returning relative path."
  (unless (laravel-uploaded-file-p file)
    (signal 'laravel-error '("Expected a `laravel-uploaded-file'")))
  (let* ((ext (downcase (or (file-name-extension (laravel-uploaded-file-filename file)) "")))
         (suffix (if (string-empty-p ext) "" (concat "." ext)))
         (name (concat (laravel-random-hex 16) suffix))
         (clean-dir (string-trim (or dir "") "/" "/"))
         (rel (if (string-empty-p clean-dir) name (format "%s/%s" clean-dir name))))
    (laravel-storage-put rel (laravel-uploaded-file-bytes file) disk app)
    rel))

(defun laravel-storage-get (rel-path &optional disk app)
  "Read raw unibyte contents of REL-PATH from DISK on APP."
  (let ((abs (laravel--storage-resolve rel-path disk app)))
    (unless (file-readable-p abs)
      (signal 'laravel-error (list (format "Storage file not found: %s" rel-path))))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert-file-contents-literally abs)
      (buffer-string))))

(defun laravel-storage-exists-p (rel-path &optional disk app)
  "Return non-nil if REL-PATH exists on DISK for APP."
  (file-regular-p (laravel--storage-resolve rel-path disk app)))

(defun laravel-storage-delete (rel-path &optional disk app)
  "Delete REL-PATH from DISK on APP if it exists."
  (let ((abs (laravel--storage-resolve rel-path disk app)))
    (when (file-exists-p abs)
      (delete-file abs)
      t)))

(defun laravel-storage-url (rel-path)
  "Return public HTTP URL path for REL-PATH on the `public' disk."
  (format "/storage/%s" (string-remove-prefix "/" (or rel-path ""))))

(provide 'laravel-storage)
;;; laravel-storage.el ends here
