;;; laravel-crypt.el --- Hashing, encryption, HMAC signing, and tokens -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Friends of Emacs-PHP development
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Provides cryptographic utilities built on Emacs's native GnuTLS and
;; secure-hash primitives: salted iterated password hashing, constant-time
;; comparison, AES-256-GCM authenticated encryption, HMAC-SHA256 signing,
;; and random token generation.

;;; Code:

(require 'cl-lib)
(require 'gnutls)
(require 'json)
(require 'laravel-core)

(defun laravel-random-bytes (n)
  "Return N pseudo-random bytes as a unibyte string."
  (or (when (and (file-readable-p "/dev/urandom") (executable-find "head"))
        (with-temp-buffer
          (set-buffer-multibyte nil)
          (let ((coding-system-for-read 'binary))
            (when (and (zerop (call-process "head" nil t nil
                                            "-c" (number-to-string n)
                                            "/dev/urandom"))
                       (= (buffer-size) n))
              (buffer-string)))))
      (let ((out (make-string n 0)))
        (dotimes (i n)
          (aset out i (random 256)))
        out)))

(defun laravel-random-hex (bytes)
  "Return a lowercase hex string of BYTES random bytes."
  (mapconcat (lambda (b) (format "%02x" b))
             (laravel-random-bytes bytes)
             ""))

(defun laravel-random-token (&optional length)
  "Return a URL-safe random token of LENGTH characters (default 40)."
  (let* ((len (or length 40))
         (raw (base64-encode-string (laravel-random-bytes len) t)))
    (substring (replace-regexp-in-string "[+/=]" "" raw)
               0 (min len (length (replace-regexp-in-string "[+/=]" "" raw))))))

(defun laravel-constant-time-equal-p (a b)
  "Compare strings A and B in constant time when lengths match."
  (and (stringp a)
       (stringp b)
       (= (length a) (length b))
       (let ((diff 0))
         (dotimes (i (length a))
           (setq diff (logior diff (logxor (aref a i) (aref b i)))))
         (zerop diff))))

(defun laravel--hmac-sha256-hex (key message)
  "Compute HMAC-SHA256 of MESSAGE with KEY as lowercase hex."
  (let ((raw (gnutls-hash-mac 'SHA256
                              (encode-coding-string key 'utf-8)
                              (encode-coding-string message 'utf-8))))
    (mapconcat (lambda (b) (format "%02x" b)) raw "")))

(defun laravel--app-secret (&optional app)
  "Return the secret key string for APP."
  (let* ((a (or app laravel-current-app))
         (k (or (and a (laravel-app-key a))
                (laravel-env "APP_KEY" "")
                "laravel-elisp-default-insecure-key")))
    (if (string-prefix-p "base64:" k)
        (condition-case nil
            (base64-decode-string (substring k 7))
          (error k))
      k)))

(defun laravel--app-cipher-key (&optional app)
  "Derive a 32-byte unibyte AES-256 key from APP's secret."
  (gnutls-hash-digest 'SHA256
                      (encode-coding-string (laravel--app-secret app) 'utf-8)))

(defun laravel-encrypt-string (plaintext &optional app)
  "Encrypt PLAINTEXT with AES-256-GCM using APP's key.
Returns a base64-encoded JSON envelope."
  (let* ((key (laravel--app-cipher-key app))
         (iv (laravel-random-bytes 12))
         (pt-bytes (encode-coding-string plaintext 'utf-8))
         (enc (gnutls-symmetric-encrypt
               'AES-256-GCM
               (copy-sequence key)
               (copy-sequence iv)
               pt-bytes))
         (ct (car enc))
         (envelope (json-serialize
                    `((iv . ,(base64-encode-string iv t))
                      (value . ,(base64-encode-string ct t))
                      (cipher . "AES-256-GCM")))))
    (base64-encode-string (encode-coding-string envelope 'utf-8) t)))

(defun laravel-decrypt-string (payload &optional app)
  "Decrypt PAYLOAD produced by `laravel-encrypt-string' using APP's key."
  (condition-case err
      (let* ((json-str (decode-coding-string (base64-decode-string payload) 'utf-8))
             (parsed (json-parse-string json-str :object-type 'plist))
             (iv (base64-decode-string (plist-get parsed :iv)))
             (ct (base64-decode-string (plist-get parsed :value)))
             (cipher (plist-get parsed :cipher))
             (key (laravel--app-cipher-key app)))
        (unless (string= cipher "AES-256-GCM")
          (signal 'laravel-error (list (format "Unsupported cipher: %s" cipher))))
        (let ((dec (gnutls-symmetric-decrypt
                    'AES-256-GCM
                    (copy-sequence key)
                    (copy-sequence iv)
                    ct)))
          (decode-coding-string (car dec) 'utf-8)))
    (error
     (signal 'laravel-error (list (format "Unable to decrypt payload: %s"
                                          (error-message-string err)))))))

(defun laravel-sign (payload &optional app)
  "Sign PAYLOAD string with APP's key and return `base64.hmac'."
  (let* ((b64 (base64-encode-string (encode-coding-string payload 'utf-8) t))
         (sig (laravel--hmac-sha256-hex (laravel--app-secret app) b64)))
    (concat b64 "." sig)))

(defun laravel-verify (signed &optional app)
  "Verify SIGNED token and return original payload, or nil if invalid."
  (when (and (stringp signed)
             (string-match "\\`\\([^.]+\\)\\.\\([0-9a-f]+\\)\\'" signed))
    (let* ((b64 (match-string 1 signed))
           (sig (match-string 2 signed))
           (expected (laravel--hmac-sha256-hex (laravel--app-secret app) b64)))
      (when (laravel-constant-time-equal-p sig expected)
        (decode-coding-string (base64-decode-string b64) 'utf-8)))))

(defun laravel--pbkdf2-hmac-sha256 (password salt rounds)
  "Compute iterated HMAC-SHA256 hash of PASSWORD with SALT for ROUNDS."
  (let ((acc (laravel--hmac-sha256-hex password (concat salt "1"))))
    (dotimes (_ (max 1 (1- rounds)))
      (setq acc (laravel--hmac-sha256-hex password acc)))
    acc))

(defun laravel-hash-make (password &optional rounds)
  "Hash PASSWORD with a random salt and return `$elisp$rounds$salt$digest'."
  (let* ((r (or rounds
                (string-to-number (or (laravel-env "BCRYPT_ROUNDS") "64"))
                64))
         (salt (laravel-random-hex 16))
         (digest (laravel--pbkdf2-hmac-sha256 password salt r)))
    (format "$elisp$%d$%s$%s" r salt digest)))

(defun laravel-hash-check (password hashed)
  "Return non-nil if PASSWORD matches HASHED."
  (when (and (stringp hashed)
             (string-match "\\`\\$elisp\\$\\([0-9]+\\)\\$\\([^$]+\\)\\$\\([0-9a-f]+\\)\\'" hashed))
    (let* ((rounds (string-to-number (match-string 1 hashed)))
           (salt (match-string 2 hashed))
           (expected (match-string 3 hashed))
           (actual (laravel--pbkdf2-hmac-sha256 password salt rounds)))
      (laravel-constant-time-equal-p actual expected))))

(provide 'laravel-crypt)
;;; laravel-crypt.el ends here
