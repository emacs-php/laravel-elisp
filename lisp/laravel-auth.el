;;; laravel-auth.el --- Session, Bearer token, password reset, verification, and policies -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Friends of Emacs-PHP development
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Provides session & remember-me authentication, Sanctum-style personal
;; access tokens (`Authorization: Bearer'), password reset tokens, signed
;; email verification links, and gate/policy authorization.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'laravel-core)
(require 'laravel-crypt)
(require 'laravel-http)
(require 'laravel-routing)
(require 'laravel-middleware)
(require 'laravel-db)
(require 'laravel-model)

(defconst laravel--remember-cookie-name "remember_web"
  "Cookie name used for persistent Remember-Me sessions.")

(defun laravel--sha256-hex (str)
  "Compute SHA-256 hex digest of STR."
  (secure-hash 'sha256 (encode-coding-string str 'utf-8)))

;;; Session & Remember-Me Authentication

(defun laravel-auth-login (user &optional req remember)
  "Log USER into the current session (and issue remember cookie if REMEMBER)."
  (let* ((r (or req laravel-current-request))
         (uid (if (listp user) (plist-get user :id) user)))
    (when r
      (setf (laravel-request-user r) (when (listp user) user))
      (when (laravel-request-session r)
        (laravel-session-put :_auth_user_id uid r))
      (when remember
        (let* ((rtok (laravel-random-token 48))
               (hashed (laravel--sha256-hex rtok)))
          (ignore-errors
            (laravel-db-execute "UPDATE users SET remember_token = ? WHERE id = ?"
                                (list hashed uid)))
          (let ((laravel-current-request r))
            (laravel-queue-cookie laravel--remember-cookie-name
                                  (laravel-sign (format "%s|%s" uid rtok))
                                  :path "/" :http-only t :same-site "Lax"
                                  :max-age (laravel-days 30))))))
    user))

(defun laravel-auth-logout (&optional req)
  "Log out the current authenticated user from session and clear remember cookie."
  (let ((r (or req laravel-current-request)))
    (when r
      (when-let* ((u (laravel-request-user r))
                  (uid (plist-get u :id)))
        (ignore-errors
          (laravel-db-execute "UPDATE users SET remember_token = NULL WHERE id = ?"
                              (list uid))))
      (setf (laravel-request-user r) nil)
      (when (laravel-request-session r)
        (laravel-session-forget :_auth_user_id r))
      (let ((laravel-current-request r))
        (laravel-queue-cookie laravel--remember-cookie-name ""
                              :path "/" :http-only t :max-age 0)))))

;;; Sanctum-style Personal Access Tokens (Bearer Auth)

(defun laravel-personal-access-tokens-create-table ()
  "Create the `personal_access_tokens' table if missing."
  (laravel-schema-create 'personal_access_tokens
    (lambda (table)
      (laravel-bp-id table)
      (laravel-bp-foreign-id table 'user_id)
      (laravel-bp-string table 'name)
      (laravel-bp-string table 'token :unique t)
      (laravel-bp-text table 'abilities :default "[\"*\"]")
      (laravel-bp-timestamp table 'last_used_at :nullable t)
      (laravel-bp-integer table 'expires_at :nullable t)
      (laravel-bp-timestamps table))))

(defun laravel-create-token (user name &optional abilities expires-in)
  "Issue a personal access token for USER with NAME, ABILITIES, and EXPIRES-IN.
Returns plist `(:plain_text_token \"<id>|<secret>\" :token ROW)'."
  (let* ((uid (if (listp user) (plist-get user :id) user))
         (secret (laravel-random-token 40))
         (hashed (laravel--sha256-hex secret))
         (ab-json (json-serialize (vconcat (or abilities '("*")))))
         (exp (and expires-in (+ (laravel-now-unix) expires-in)))
         (now (laravel-now-iso))
         (tid (laravel-db-insert-get-id
               (concat "INSERT INTO personal_access_tokens "
                       "(user_id, name, token, abilities, expires_at, created_at, updated_at) "
                       "VALUES (?, ?, ?, ?, ?, ?, ?)")
               (list uid name hashed ab-json exp now now)))
         (row (car (laravel-db-select
                    "SELECT * FROM personal_access_tokens WHERE id = ?" (list tid)))))
    (list :plain_text_token (format "%d|%s" tid secret)
          :token row)))

(defun laravel-auth-user-from-bearer (&optional req)
  "Authenticate and return user via `Authorization: Bearer <id>|<secret>' on REQ."
  (let* ((r (or req laravel-current-request))
         (raw (and r (laravel-request-bearer-token r))))
    (when (and raw (string-match "\\`\\([0-9]+\\)|\\(.+\\)\\'" raw))
      (let* ((tid (string-to-number (match-string 1 raw)))
             (secret (match-string 2 raw))
             (row (car (ignore-errors
                         (laravel-db-select
                          "SELECT * FROM personal_access_tokens WHERE id = ? LIMIT 1"
                          (list tid)))))
             (exp (and row (plist-get row :expires_at))))
        (when (and row
                   (or (null exp) (<= (laravel-now-unix) exp))
                   (laravel-constant-time-equal-p
                    (plist-get row :token)
                    (laravel--sha256-hex secret)))
          (ignore-errors
            (laravel-db-execute
             "UPDATE personal_access_tokens SET last_used_at = ? WHERE id = ?"
             (list (laravel-now-iso) tid)))
          (let ((u (ignore-errors (laravel-model-find 'user (plist-get row :user_id)))))
            (when u
              (laravel-request-set-attribute :access_token row r)
              (setf (laravel-request-user r) u)
              u)))))))

(defun laravel-token-can-p (ability &optional req)
  "Return non-nil if REQ's Bearer token (or session user) grants ABILITY."
  (let* ((r (or req laravel-current-request))
         (tok (and r (laravel-request-attribute :access_token nil r)))
         (ab-name (if (symbolp ability) (symbol-name ability) ability)))
    (if (null tok)
        (laravel-auth-check r)
      (let ((abilities (condition-case nil
                           (json-parse-string (or (plist-get tok :abilities) "[]")
                                              :array-type 'list)
                         (error nil))))
        (not (null (or (member "*" abilities)
                       (member ab-name abilities))))))))

(defun laravel-revoke-current-token (&optional req)
  "Delete the Bearer personal access token used on REQ."
  (let* ((r (or req laravel-current-request))
         (tok (and r (laravel-request-attribute :access_token nil r))))
    (when tok
      (laravel-db-execute "DELETE FROM personal_access_tokens WHERE id = ?"
                          (list (plist-get tok :id)))
      t)))

(defun laravel-revoke-all-tokens (user)
  "Delete all personal access tokens belonging to USER."
  (let ((uid (if (listp user) (plist-get user :id) user)))
    (laravel-db-execute "DELETE FROM personal_access_tokens WHERE user_id = ?"
                        (list uid))))

(defun laravel--auth-user-from-remember (&optional req)
  "Restore authenticated user from signed Remember-Me cookie on REQ."
  (let* ((r (or req laravel-current-request))
         (raw (and r (laravel-request-cookie laravel--remember-cookie-name nil r)))
         (verified (and raw (laravel-verify raw))))
    (when (and verified (string-match "\\`\\([0-9]+\\)|\\(.+\\)\\'" verified))
      (let* ((uid (string-to-number (match-string 1 verified)))
             (rtok (match-string 2 verified))
             (u (ignore-errors (laravel-model-find 'user uid)))
             (stored (and u (plist-get u :remember_token))))
        (when (and u (stringp stored)
                   (laravel-constant-time-equal-p stored (laravel--sha256-hex rtok)))
          (when (laravel-request-session r)
            (laravel-session-put :_auth_user_id uid r))
          (setf (laravel-request-user r) u)
          u)))))

(defun laravel-auth-user (&optional req)
  "Return the currently authenticated user record for REQ, or nil.
Checks cached user, session, Bearer personal access token, and Remember cookie."
  (let ((r (or req laravel-current-request)))
    (when r
      (or (laravel-request-user r)
          (let ((uid (and (laravel-request-session r)
                          (laravel-session-get :_auth_user_id nil r))))
            (when uid
              (let ((u (ignore-errors (laravel-model-find 'user uid))))
                (setf (laravel-request-user r) u)
                u)))
          (laravel-auth-user-from-bearer r)
          (laravel--auth-user-from-remember r)))))

(defun laravel-auth-check (&optional req)
  "Return non-nil if a user is authenticated on REQ."
  (not (null (laravel-auth-user req))))

(defun laravel-auth-attempt (email password &optional req remember)
  "Verify EMAIL and PASSWORD against `user' model and log in on success."
  (let ((user (laravel-first (laravel-where (laravel-model-query 'user) 'email email))))
    (when (and user (laravel-hash-check password (plist-get user :password)))
      (laravel-auth-login user req remember)
      user)))

(defun laravel-auth-middleware (req next)
  "Require an authenticated user on REQ, else return 401 or redirect to /login."
  (if (laravel-auth-check req)
      (funcall next req)
    (if (laravel-request-wants-json-p req)
        (laravel-abort 401 "Unauthenticated.")
      (laravel-redirect "/login"))))

(defun laravel-auth-sanctum-middleware (req next)
  "Require session or Bearer token authentication, aborting with 401 otherwise."
  (unless (laravel-auth-check req)
    (laravel-abort 401 "Unauthenticated."))
  (funcall next req))

(defun laravel-guest-middleware (req next)
  "Redirect authenticated users away from guest-only routes."
  (if (laravel-auth-check req)
      (laravel-redirect "/")
    (funcall next req)))

;;; Password Reset Tokens

(defun laravel-password-reset-tokens-create-table ()
  "Create the `password_reset_tokens' table if missing."
  (laravel-schema-create 'password_reset_tokens
    (lambda (table)
      (laravel-bp-id table)
      (laravel-bp-string table 'email :unique t)
      (laravel-bp-string table 'token)
      (laravel-bp-integer table 'created_at_unix))))

(defun laravel-password-create-token (email)
  "Generate and persist a password reset token for EMAIL, returning plain token."
  (let* ((plain (laravel-random-token 48))
         (hashed (laravel--sha256-hex plain))
         (now (laravel-now-unix)))
    (laravel-db-execute "DELETE FROM password_reset_tokens WHERE email = ?" (list email))
    (laravel-db-execute
     "INSERT INTO password_reset_tokens (email, token, created_at_unix) VALUES (?, ?, ?)"
     (list email hashed now))
    plain))

(defun laravel-password-reset (email token new-password &optional ttl-seconds)
  "Verify reset TOKEN for EMAIL (within TTL-SECONDS) and update NEW-PASSWORD.
Returns the updated user plist on success, or nil if invalid/expired."
  (let* ((ttl (or ttl-seconds 3600))
         (row (car (laravel-db-select
                    "SELECT * FROM password_reset_tokens WHERE email = ? LIMIT 1"
                    (list email)))))
    (when (and row
               (<= (- (laravel-now-unix) (plist-get row :created_at_unix)) ttl)
               (laravel-constant-time-equal-p
                (plist-get row :token)
                (laravel--sha256-hex token)))
      (let ((u (laravel-first (laravel-where (laravel-model-query 'user) 'email email))))
        (when u
          (laravel-db-execute "DELETE FROM password_reset_tokens WHERE email = ?" (list email))
          (laravel-model-update 'user u (list :password (laravel-hash-make new-password))))))))

;;; Email Verification

(defun laravel-user-verified-p (&optional user)
  "Return non-nil if USER (default `laravel-auth-user') has verified their email."
  (let ((u (or user (laravel-auth-user))))
    (not (null (and u (laravel-non-blank (plist-get u :email_verified_at)))))))

(defun laravel-email-verification-url (user &optional expires-in route-name)
  "Generate a temporary signed verification URL for USER (default 3600s)."
  (let* ((uid (plist-get user :id))
         (hash (laravel--sha256-hex (plist-get user :email)))
         (ttl (or expires-in 3600)))
    (if route-name
        (laravel-temporary-signed-route-url route-name ttl (list :id uid :hash hash))
      (laravel-signed-url (format "/email/verify/%s/%s" uid hash) nil ttl))))

(defun laravel-verify-email-request (&optional req)
  "Validate signed email verification REQ and mark user verified."
  (let ((r (laravel-request req)))
    (unless (laravel-request-has-valid-signature-p r)
      (laravel-abort 403 "Invalid or expired verification link."))
    (let* ((uid (laravel-request-param 'id r))
           (hash (laravel-request-param 'hash r))
           (u (and uid (laravel-model-find-or-fail 'user uid)))
           (expected (laravel--sha256-hex (plist-get u :email))))
      (unless (laravel-constant-time-equal-p (or hash "") expected)
        (laravel-abort 403 "Invalid verification hash."))
      (if (laravel-user-verified-p u)
          u
        (laravel-model-update 'user u (list :email_verified_at (laravel-now-iso)))))))

(defun laravel-verified-middleware (req next)
  "Require an authenticated user with a verified email address on REQ."
  (unless (laravel-auth-check req)
    (laravel-abort 401 "Unauthenticated."))
  (unless (laravel-user-verified-p (laravel-auth-user req))
    (laravel-abort 403 "Your email address is not verified."))
  (funcall next req))

;;; Gates & Policies

(defun laravel-define-gate (ability fn &optional app)
  "Register authorization gate ABILITY with FN `(fn user &optional subject)'."
  (puthash ability fn (laravel-app-gates (laravel-app app)))
  ability)

(defun laravel-define-policy (model-sym ability fn &optional app)
  "Register policy ABILITY for MODEL-SYM with predicate FN `(fn user subject)'."
  (let* ((a (laravel-app app))
         (policies (laravel-app-policies a))
         (tbl (or (gethash model-sym policies)
                  (let ((ht (make-hash-table :test 'eq)))
                    (puthash model-sym ht policies)
                    ht))))
    (puthash ability fn tbl)
    ability))

(defun laravel-can-p (ability &optional subject user)
  "Return non-nil if USER is authorized for ABILITY on SUBJECT."
  (let* ((a (laravel-app))
         (u (or user (laravel-auth-user)))
         (model-sym (and (listp subject) (plist-get subject :_model)))
         (policy-tbl (and model-sym (gethash model-sym (laravel-app-policies a))))
         (policy-fn (and policy-tbl (gethash ability policy-tbl)))
         (gate-fn (gethash ability (laravel-app-gates a))))
    (cond
     (policy-fn (not (null (funcall policy-fn u subject))))
     (gate-fn (not (null (funcall gate-fn u subject))))
     (t nil))))

(defun laravel-authorize (ability &optional subject user)
  "Authorize ABILITY on SUBJECT for USER, or abort with 403 Forbidden."
  (unless (laravel-can-p ability subject user)
    (laravel-abort 403 "This action is unauthorized."))
  t)

(provide 'laravel-auth)
;;; laravel-auth.el ends here
