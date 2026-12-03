;;; auth.el --- Authentication handlers (register, login, logout, me) -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-core)
(require 'laravel-crypt)
(require 'laravel-http)
(require 'laravel-middleware)
(require 'laravel-validation)
(require 'laravel-model)
(require 'laravel-auth)

(defun app-auth-register (req)
  "Register a new user account and log them into the session."
  (let* ((input (laravel-validate req
                  '((name :required :string (:max 255))
                    (email :required :email (:unique users email))
                    (password :required :string (:min 8) :confirmed))))
         (user (user-create
                (list :name (plist-get input :name)
                      :email (plist-get input :email)
                      :password (laravel-hash-make (plist-get input :password))))))
    (laravel-session-regenerate req)
    (laravel-auth-login user req)
    (if (laravel-request-wants-json-p req)
        (laravel-response-json (list :user user) 201)
      (laravel-redirect "/"))))

(defun app-auth-login (req)
  "Authenticate an existing user by email and password."
  (let* ((input (laravel-validate req
                  '((email :required :email)
                    (password :required :string))))
         (email (plist-get input :email))
         (password (plist-get input :password))
         (user (laravel-auth-attempt email password req)))
    (unless user
      (signal 'laravel-validation-error
              (list 422 '(("email" "These credentials do not match our records.")) nil)))
    (laravel-session-regenerate req)
    (laravel-auth-login user req)
    (if (laravel-request-wants-json-p req)
        (laravel-response-json (list :user user))
      (laravel-redirect "/"))))

(defun app-auth-logout (req)
  "Log out the active user and regenerate session."
  (laravel-auth-logout req)
  (laravel-session-regenerate req)
  (if (laravel-request-wants-json-p req)
      (laravel-make-response :status 204 :body "")
    (laravel-redirect "/")))

(defun app-auth-me (req)
  "Return the currently authenticated user."
  (let ((user (laravel-auth-user req)))
    (laravel-response-json (list :user user))))

(provide 'app-handler-auth)
;;; auth.el ends here
