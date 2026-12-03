;;; laravel.el --- Full-stack web framework for Emacs Lisp -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Friends of Emacs-PHP development
;; Author: USAMI Kenta <tadsan@zonu.me>
;; Maintainer: USAMI Kenta <tadsan@zonu.me>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: web, framework, http, orm, laravel
;; URL: https://github.com/emacs-php/laravel-elisp
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; laravel-elisp brings Laravel's full-stack web architecture—routing,
;; middleware, validation, SQLite ORM & migrations, S-exp HTML & file views,
;; Inertia.js, auth & policies, cache, queues, scheduler, Artisan console,
;; and ERT feature testing—into idiomatic Emacs Lisp.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'laravel-core)
(require 'laravel-crypt)
(require 'laravel-http)
(require 'laravel-routing)
(require 'laravel-middleware)
(require 'laravel-validation)
(require 'laravel-db)
(require 'laravel-model)
(require 'laravel-view)
(require 'laravel-inertia)
(require 'laravel-auth)
(require 'laravel-cache)
(require 'laravel-async)
(require 'laravel-storage)
(require 'laravel-http-client)
(require 'laravel-broadcast)
(require 'laravel-mail)
(require 'laravel-features)
(require 'laravel-handler)
(require 'laravel-console)

;;; Application configuration & booting

(defun laravel-configure (&rest opts)
  "Create and configure a `laravel-app' from keyword OPTS.
Options:
  :name           Application name (default from APP_NAME or \"Laravel\")
  :env            Environment string (default from APP_ENV or \"local\")
  :debug          Debug flag (default t)
  :key            App secret key (default from APP_KEY)
  :base-path      Project root directory (default `default-directory')
  :url            Base URL (default from APP_URL)
  :db-database    SQLite file path or \":memory:\"
  :routes         List of route registrar functions `(fn app)' or zero-arg
  :middleware     Alist mapping group (`web', `api') to middleware list
  :migrations     List of migration entries or function returning them
  :seeders        List of seeder functions or function returning them
  :listeners      Alist of `(event-sym . listener-fn)' or registrar function
  :schedule       Function `(fn app)' registering scheduled tasks
  :inertia-share  Function `(fn req)' returning shared Inertia props
  :env-overrides  Alist of `(KEY . VALUE)' environment overrides"
  (let* ((base (expand-file-name (or (plist-get opts :base-path) default-directory)))
         (app (laravel--make-app :base-path base)))
    ;; Load .env file if present
    (dolist (kv (laravel-load-dotenv (expand-file-name ".env" base)))
      (puthash (car kv) (cdr kv) (laravel-app-env-vars app)))
    ;; Apply explicit overrides (e.g. from test harness)
    (dolist (kv (plist-get opts :env-overrides))
      (puthash (car kv) (cdr kv) (laravel-app-env-vars app)))
    (setf (laravel-app-name app)
          (or (plist-get opts :name) (laravel-env "APP_NAME" "Laravel" app)))
    (setf (laravel-app-env app)
          (or (plist-get opts :env) (laravel-env "APP_ENV" "local" app)))
    (setf (laravel-app-debug app)
          (if (plist-member opts :debug)
              (plist-get opts :debug)
            (string= (downcase (laravel-env "APP_DEBUG" "true" app)) "true")))
    (setf (laravel-app-key app)
          (or (plist-get opts :key) (laravel-env "APP_KEY" "base64:AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA=" app)))
    (setf (laravel-app-url app)
          (or (plist-get opts :url) (laravel-env "APP_URL" "http://127.0.0.1:8000" app)))
    (setf (laravel-app-db-database app)
          (or (plist-get opts :db-database)
              (laravel-env "DB_DATABASE" ":memory:" app)))
    (setf (laravel-app-cache-driver app)
          (intern (or (plist-get opts :cache-driver)
                      (laravel-env "CACHE_DRIVER" "memory" app))))
    (setf (laravel-app-queue-driver app)
          (intern (or (plist-get opts :queue-driver)
                      (laravel-env "QUEUE_CONNECTION" "sync" app))))
    (setf (laravel-app-session-driver app)
          (intern (or (plist-get opts :session-driver)
                      (laravel-env "SESSION_DRIVER" "memory" app))))
    (setf (laravel-app-router app) (laravel-make-router))
    (setf (laravel-app-route-registrars app) (plist-get opts :routes))
    (setf (laravel-app-channel-registrars app) (plist-get opts :channels))
    (setf (laravel-app-middleware-groups app)
          (or (plist-get opts :middleware)
              '((web laravel-session-middleware
                     laravel-csrf-middleware
                     laravel-inertia-middleware)
                (api laravel-cors-middleware))))
    (let ((migs (plist-get opts :migrations)))
      (setf (laravel-app-migrations app)
            (if (functionp migs) (funcall migs) migs)))
    (let ((seeds (plist-get opts :seeders)))
      (setf (laravel-app-seeders app)
            (if (functionp seeds) (funcall seeds) seeds)))
    (setf (laravel-app-inertia-share app) (plist-get opts :inertia-share))
    (when (plist-get opts :inertia-error-page)
      (setf (laravel-app-inertia-error-page app) (plist-get opts :inertia-error-page)))
    (when (plist-get opts :view-paths)
      (setf (laravel-app-view-paths app) (plist-get opts :view-paths)))
    ;; Config defaults
    (laravel-config-set 'app.name (laravel-app-name app) app)
    (laravel-config-set 'app.env (laravel-app-env app) app)
    (laravel-config-set 'app.url (laravel-app-url app) app)
    (laravel-config-set 'app.debug (laravel-app-debug app) app)
    ;; Store raw hooks to run at boot
    (puthash :_listeners-opt (plist-get opts :listeners) (laravel-app-config app))
    (puthash :_schedule-opt (plist-get opts :schedule) (laravel-app-config app))
    (puthash :_boot-opt (plist-get opts :boot) (laravel-app-config app))
    app))

(defun laravel-boot (app)
  "Boot APP: register models, factories, routes, listeners, and schedule."
  (unless (laravel-app-booted app)
    (laravel-with-app app
      ;; Copy globally registered models & factories onto app
      (maphash (lambda (k v) (puthash k v (laravel-app-models app)))
               laravel--registered-models)
      (maphash (lambda (k v) (puthash k v (laravel-app-factories app)))
               laravel--registered-factories)
      (maphash (lambda (k v) (puthash k v (laravel-app-queue-jobs app)))
               laravel--registered-jobs)
      ;; Run route & channel registrars
      (dolist (reg (laravel-app-route-registrars app))
        (funcall reg))
      (dolist (ch-reg (laravel-app-channel-registrars app))
        (funcall ch-reg))
      ;; Register listeners
      (let ((listeners-opt (gethash :_listeners-opt (laravel-app-config app))))
        (cond
         ((functionp listeners-opt) (funcall listeners-opt app))
         ((listp listeners-opt)
          (dolist (pair listeners-opt)
            (laravel-listen (car pair) (cdr pair) app)))))
      ;; Register schedule
      (let ((sched-opt (gethash :_schedule-opt (laravel-app-config app))))
        (when (functionp sched-opt)
          (funcall sched-opt app)))
      ;; Boot callback
      (let ((boot-opt (gethash :_boot-opt (laravel-app-config app))))
        (when (functionp boot-opt)
          (funcall boot-opt app)))
      (setf (laravel-app-booted app) t)))
  app)

;;; Declarative Application Bootstrap (`laravel-defapp')

(defun laravel-resolve-app-root (&optional file)
  "Resolve application root directory from FILE (e.g. `bootstrap/app.el')."
  (let* ((f (or file load-file-name buffer-file-name default-directory))
         (dir (if (file-directory-p f)
                  (file-name-as-directory (expand-file-name f))
                (file-name-directory (expand-file-name f))))
         (folder (file-name-nondirectory (directory-file-name dir))))
    (if (string= folder "bootstrap")
        (file-name-directory (directory-file-name dir))
      dir)))

(defun laravel-load-modules (root-dir modules)
  "Load relative Lisp MODULES list under ROOT-DIR."
  (dolist (mod modules)
    (let* ((rel (if (string-suffix-p ".el" mod) mod (concat mod ".el")))
           (abs (expand-file-name rel root-dir)))
      (load abs nil t))))

(defmacro laravel-defapp (prefix &rest opts)
  "Define `<PREFIX>-app-root-dir', `<PREFIX>-app-configure',
`<PREFIX>-app-create', and `<PREFIX>-test-app' from OPTS plist.
Recognizes `:load' (list of relative module paths to load before wiring)
and forwards remaining options to `laravel-configure'."
  (declare (indent 1))
  (let* ((p (symbol-name prefix))
         (root-sym (intern (format "%s-app-root-dir" p)))
         (cfg-fn (intern (format "%s-app-configure" p)))
         (create-fn (intern (format "%s-app-create" p)))
         (test-fn (intern (format "%s-test-app" p)))
         (raw-mods (plist-get opts :load))
         (mods (if (and (consp raw-mods) (eq (car raw-mods) 'quote))
                   (cadr raw-mods)
                 raw-mods))
         (db-opt (plist-get opts :db-database))
         (pass-opts nil)
         (cur opts))
    (while cur
      (let ((k (car cur))
            (v (cadr cur)))
        (unless (memq k '(:load :db-database))
          (push k pass-opts)
          (push v pass-opts)))
      (setq cur (cddr cur)))
    (setq pass-opts (nreverse pass-opts))
    `(progn
       (defconst ,root-sym (laravel-resolve-app-root)
         ,(format "Root directory of the `%s' application." p))
       ,@(when mods
           `((laravel-load-modules ,root-sym ',mods)))
       (defun ,cfg-fn (&rest extra-opts)
         ,(format "Configure and return a `laravel-app' for `%s'." p)
         (apply #'laravel-configure
                (append
                 extra-opts
                 (list :base-path ,root-sym
                       ,@(when db-opt
                           `(:db-database (or (getenv "DB_DATABASE") ,db-opt)))
                       ,@pass-opts))))
       (defun ,create-fn (&rest extra-opts)
         ,(format "Create and boot the `%s' application." p)
         (let ((app (apply #',cfg-fn extra-opts)))
           (setq laravel-current-app app)
           (laravel-boot app)))
       (defun ,test-fn (&rest extra-opts)
         ,(format "Create an in-memory test `laravel-app' for `%s'." p)
         (apply #',cfg-fn
                (append extra-opts
                        (list :env "testing" :db-database ":memory:"))))
       (provide ',(intern (format "%s-bootstrap" p))))))

;;; Request Dispatch Lifecycle

(defun laravel--dispatch-matched-route (app req)
  "Match REQ on APP's router and execute route middleware + handler."
  (let* ((router (laravel-app-router app))
         (matched (laravel-router-match router
                                       (laravel-request-method req)
                                       (laravel-request-path req))))
    (if (null matched)
        (or (laravel-serve-static req)
            (laravel-serve-static req (laravel-storage-root 'public app) "/storage/")
            (let ((fallback (laravel-router-fallback router)))
              (if fallback
                  (laravel-coerce-response (funcall fallback req))
                (laravel-abort 404 (format "Route not found: %s %s"
                                           (laravel-request-method req)
                                           (laravel-request-path req))))))
      (let* ((route (car matched))
             (params (cdr matched))
             (group (laravel-route-group route))
             (group-mw (cdr (assq group (laravel-app-middleware-groups app))))
             (route-mw (laravel-route-middleware route))
             (combined-mw (append group-mw route-mw))
             (all-mw (if (memq 'laravel-session-middleware combined-mw)
                         (cl-loop for mw in combined-mw
                                  collect mw
                                  when (eq mw 'laravel-session-middleware)
                                  collect 'laravel-error-handler-middleware)
                       combined-mw))
             (handler (laravel-route-handler route)))
        (setf (laravel-request-route req) route
              (laravel-request-route-params req) params)
        (laravel-run-pipeline
         all-mw
         req
         (lambda (final-req)
           (let ((laravel-current-request final-req))
             (laravel-coerce-response (funcall handler final-req)))))))))

(defun laravel-handle-request (app req)
  "Execute the full HTTP request lifecycle for REQ against booted APP."
  (laravel-boot app)
  (laravel-with-app app
    (let* ((laravel-current-request req)
           (res (laravel-run-pipeline
                 '(laravel-error-handler-middleware
                   laravel-method-override-middleware)
                 req
                 (lambda (r)
                   (laravel--dispatch-matched-route app r)))))
      (dolist (ck (laravel-request-pending-cookies req))
        (apply #'laravel-response-with-cookie res ck))
      res)))

(setq laravel-server-dispatcher #'laravel-handle-request)

(provide 'laravel)
;;; laravel.el ends here
