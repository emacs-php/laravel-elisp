;;; laravel-auth.el --- Session authentication and gate/policy authorization -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Friends of Emacs-PHP development
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Provides session-based user authentication (`laravel-auth-login',
;; `laravel-auth-attempt', `laravel-auth-user'), route auth middleware,
;; and gate/policy authorization (`laravel-define-gate', `laravel-can-p',
;; `laravel-authorize').

;;; Code:

(require 'cl-lib)
(require 'laravel-core)
(require 'laravel-crypt)
(require 'laravel-http)
(require 'laravel-middleware)
(require 'laravel-model)

(defun laravel-auth-login (user &optional req)
  "Log USER into the current session."
  (let* ((r (or req laravel-current-request))
         (uid (if (listp user) (plist-get user :id) user)))
    (when r
      (setf (laravel-request-user r) (when (listp user) user))
      (laravel-session-put :_auth_user_id uid r))
    user))

(defun laravel-auth-logout (&optional req)
  "Log out the current authenticated user from session."
  (let ((r (or req laravel-current-request)))
    (when r
      (setf (laravel-request-user r) nil)
      (laravel-session-forget :_auth_user_id r))))

(defun laravel-auth-user (&optional req)
  "Return the currently authenticated user record for REQ, or nil."
  (let ((r (or req laravel-current-request)))
    (when r
      (or (laravel-request-user r)
          (let ((uid (laravel-session-get :_auth_user_id nil r)))
            (when uid
              (let ((u (ignore-errors (laravel-model-find 'user uid))))
                (setf (laravel-request-user r) u)
                u)))))))

(defun laravel-auth-check (&optional req)
  "Return non-nil if a user is authenticated on REQ."
  (not (null (laravel-auth-user req))))

(defun laravel-auth-attempt (email password &optional req)
  "Verify EMAIL and PASSWORD against `user' model and log in on success."
  (let ((user (laravel-first (laravel-where (laravel-model-query 'user) 'email email))))
    (when (and user (laravel-hash-check password (plist-get user :password)))
      (laravel-auth-login user req)
      user)))

(defun laravel-auth-middleware (req next)
  "Require an authenticated user on REQ, else return 401 or redirect to /login."
  (if (laravel-auth-check req)
      (funcall next req)
    (if (laravel-request-wants-json-p req)
        (laravel-abort 401 "Unauthenticated.")
      (laravel-redirect "/login"))))

(defun laravel-guest-middleware (req next)
  "Redirect authenticated users away from guest-only routes."
  (if (laravel-auth-check req)
      (laravel-redirect "/")
    (funcall next req)))

;;; Gates & Policies

(defun laravel-define-gate (ability fn &optional app)
  "Register authorization gate ABILITY with predicate FN `(fn user &optional subject)'."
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
  "Return non-nil if USER (default current user) is authorized for ABILITY on SUBJECT."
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
