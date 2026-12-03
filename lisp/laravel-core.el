;;; laravel-core.el --- Core application, context, container, and config -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Friends of Emacs-PHP development
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Provides the core `laravel-app' structure, dynamic context variables,
;; configuration & .env loading, service container, clock/time-travel,
;; and structured condition types for HTTP and validation errors.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'map)

(defconst laravel-version "0.1.0"
  "Current version of laravel-elisp.")

;;; Dynamic context variables

(defvar laravel-current-app nil
  "Dynamically bound `laravel-app' instance for the active execution.")

(defvar laravel-current-request nil
  "Dynamically bound `laravel-request' instance for the active HTTP request.")

(defvar laravel-current-time nil
  "Dynamically bound override timestamp (seconds or encoded time) for testing.")

;;; Error conditions

(define-error 'laravel-error "Laravel framework error")
(define-error 'laravel-http-error "HTTP error" 'laravel-error)
(define-error 'laravel-not-found-error "Not Found" 'laravel-http-error)
(define-error 'laravel-unauthorized-error "Forbidden" 'laravel-http-error)
(define-error 'laravel-unauthenticated-error "Unauthorized" 'laravel-http-error)
(define-error 'laravel-validation-error "Validation failed" 'laravel-http-error)

(defun laravel-abort (status &optional message headers)
  "Signal an HTTP error condition with STATUS, MESSAGE, and HEADERS."
  (let ((err-sym (pcase status
                   (401 'laravel-unauthenticated-error)
                   (403 'laravel-unauthorized-error)
                   (404 'laravel-not-found-error)
                   (422 'laravel-validation-error)
                   (_ 'laravel-http-error))))
    (signal err-sym (list status (or message (format "HTTP %d" status)) headers))))

;;; Application structure

(cl-defstruct (laravel-app
               (:constructor laravel--make-app)
               (:copier nil))
  "Represents a configured and bootable Laravel-Elisp application."
  (name "Laravel")
  (env "local")
  (debug t)
  (key "")
  (base-path default-directory)
  (url "http://127.0.0.1:8000")
  (config (make-hash-table :test 'equal))
  (env-vars (make-hash-table :test 'equal))
  (bindings (make-hash-table :test 'eq))
  (singletons (make-hash-table :test 'eq))
  (instances (make-hash-table :test 'eq))
  (router nil)
  (middleware-groups nil)
  (route-registrars nil)
  (db nil)
  (db-driver 'sqlite)
  (db-database ":memory:")
  (migrations nil)
  (seeders nil)
  (models (make-hash-table :test 'eq))
  (factories (make-hash-table :test 'eq))
  (session-driver 'memory)
  (session-store (make-hash-table :test 'equal))
  (cache-driver 'memory)
  (cache-store (make-hash-table :test 'equal))
  (queue-driver 'sync)
  (queue-jobs (make-hash-table :test 'eq))
  (queue-pending nil)
  (event-listeners (make-hash-table :test 'eq))
  (gates (make-hash-table :test 'eq))
  (policies (make-hash-table :test 'eq))
  (commands (make-hash-table :test 'equal))
  (schedule-tasks nil)
  (view-paths nil)
  (view-globals nil)
  (inertia-share nil)
  (inertia-error-page "Error")
  (inertia-root-view "app")
  (inertia-version "1")
  (channel-registrars nil)
  (broadcast-channels nil)
  (ws-subscribers (make-hash-table :test 'equal))
  (ws-presence (make-hash-table :test 'equal))
  (fakes (make-hash-table :test 'eq))
  (booted nil))

(defun laravel-app (&optional app)
  "Return APP or the current dynamically bound `laravel-current-app'."
  (or app
      laravel-current-app
      (signal 'laravel-error '("No active Laravel application in dynamic scope"))))

(defmacro laravel-with-app (app &rest body)
  "Execute BODY with `laravel-current-app' dynamically bound to APP."
  (declare (indent 1) (debug t))
  `(let ((laravel-current-app ,app))
     ,@body))

;;; Configuration & .env support

(defun laravel-load-dotenv (file)
  "Parse dotenv FILE into an alist of (KEY . VALUE) strings."
  (when (file-readable-p file)
    (let (result)
      (with-temp-buffer
        (insert-file-contents file)
        (goto-char (point-min))
        (while (not (eobp))
          (let ((line (string-trim (buffer-substring-no-properties
                                    (line-beginning-position)
                                    (line-end-position)))))
            (when (and (not (string-empty-p line))
                       (not (string-prefix-p "#" line))
                       (string-match "\\`\\([A-Za-z_][A-Za-z0-9_]*\\)=\\(.*\\)\\'" line))
              (let ((k (match-string 1 line))
                    (v (string-trim (match-string 2 line))))
                (when (or (and (string-prefix-p "\"" v) (string-suffix-p "\"" v))
                          (and (string-prefix-p "'" v) (string-suffix-p "'" v)))
                  (setq v (substring v 1 -1)))
                (push (cons k v) result))))
          (forward-line 1)))
      (nreverse result))))

(defun laravel-env (key &optional default app)
  "Look up environment variable KEY from APP overrides, OS env, or DEFAULT."
  (let* ((k (if (symbolp key) (symbol-name key) key))
         (a (or app laravel-current-app))
         (override (and a (gethash k (laravel-app-env-vars a) :missing))))
    (cond
     ((and override (not (eq override :missing))) override)
     ((getenv k))
     (t default))))

(defun laravel-config (key &optional default app)
  "Get configuration value for KEY (symbol or string like `app.name')."
  (let* ((a (laravel-app app))
         (k (if (symbolp key) (symbol-name key) key))
         (val (gethash k (laravel-app-config a) :missing)))
    (if (eq val :missing) default val)))

(defun laravel-config-set (key value &optional app)
  "Set configuration KEY to VALUE on APP."
  (let* ((a (laravel-app app))
         (k (if (symbolp key) (symbol-name key) key)))
    (puthash k value (laravel-app-config a))
    value))

;;; Service container

(defun laravel-bind (abstract factory &optional app)
  "Register a transient FACTORY for ABSTRACT in APP's container."
  (let ((a (laravel-app app)))
    (puthash abstract factory (laravel-app-bindings a))
    abstract))

(defun laravel-singleton (abstract factory &optional app)
  "Register a singleton FACTORY for ABSTRACT in APP's container."
  (let ((a (laravel-app app)))
    (puthash abstract factory (laravel-app-singletons a))
    (remhash abstract (laravel-app-instances a))
    abstract))

(defun laravel-instance (abstract value &optional app)
  "Bind an existing VALUE instance for ABSTRACT in APP's container."
  (let ((a (laravel-app app)))
    (puthash abstract value (laravel-app-instances a))
    value))

(defun laravel-scoped (abstract factory &optional app)
  "Register a request-scoped FACTORY for ABSTRACT in APP's container."
  (let ((a (laravel-app app)))
    (puthash abstract (cons :scoped factory) (laravel-app-bindings a))
    abstract))

(defun laravel-make (abstract &optional app &rest args)
  "Resolve ABSTRACT from APP's service container, passing ARGS to factory."
  (let* ((a (laravel-app app))
         (inst (gethash abstract (laravel-app-instances a) :missing)))
    (if (not (eq inst :missing))
        inst
      (let ((singleton-fn (gethash abstract (laravel-app-singletons a))))
        (if singleton-fn
            (let ((val (apply singleton-fn a args)))
              (puthash abstract val (laravel-app-instances a))
              val)
          (let ((binding (gethash abstract (laravel-app-bindings a))))
            (cond
             ((and (consp binding) (eq (car binding) :scoped))
              (if (and laravel-current-request
                       (fboundp 'laravel-request-attribute)
                       (fboundp 'laravel-request-set-attribute))
                  (let* ((cache (laravel-request-attribute :_scoped_services nil laravel-current-request))
                         (cached (assq abstract cache)))
                    (if cached
                        (cdr cached)
                      (let ((val (apply (cdr binding) a args)))
                        (laravel-request-set-attribute
                         :_scoped_services
                         (cons (cons abstract val) cache)
                         laravel-current-request)
                        val)))
                (apply (cdr binding) a args)))
             ((functionp binding)
              (apply binding a args))
             (t
              (signal 'laravel-error
                      (list (format "Service %S is not bound in container" abstract)))))))))))

;;; Time & Clock

(defun laravel-now ()
  "Return current time as an Emacs time value, honoring `laravel-current-time'."
  (cond
   ((null laravel-current-time) (current-time))
   ((numberp laravel-current-time) (seconds-to-time laravel-current-time))
   (t laravel-current-time)))

(defun laravel-now-iso ()
  "Return the current UTC timestamp formatted in ISO-8601."
  (format-time-string "%Y-%m-%dT%H:%M:%SZ" (laravel-now) t))

(defun laravel-now-sql ()
  "Return the current UTC timestamp formatted for SQL DATETIME."
  (format-time-string "%Y-%m-%d %H:%M:%S" (laravel-now) t))

(defun laravel-now-unix ()
  "Return the current Unix epoch time as an integer."
  (truncate (float-time (laravel-now))))

(defun laravel-seconds (n)
  "Return N seconds."
  n)

(defun laravel-minutes (n)
  "Return N minutes in seconds."
  (* n 60))

(defun laravel-hours (n)
  "Return N hours in seconds."
  (* n 3600))

(defun laravel-days (n)
  "Return N days in seconds."
  (* n 86400))

(defmacro laravel-travel (offset-seconds &rest body)
  "Execute BODY with `laravel-current-time' shifted by OFFSET-SECONDS."
  (declare (indent 1) (debug t))
  `(let ((laravel-current-time
          (+ (float-time (laravel-now)) ,offset-seconds)))
     ,@body))

;;; String & Path helpers

(defun laravel-slug (str)
  "Convert STR into a URL-friendly lowercase slug."
  (let* ((s (downcase (or str "")))
         (s (replace-regexp-in-string "[^a-z0-9]+" "-" s))
         (s (replace-regexp-in-string "\\`-+\\|-+\\'" "" s)))
    s))

(defun laravel-pluralize (word)
  "Simple English pluralizer for table-name conventions."
  (let ((w (downcase word)))
    (cond
     ((string-match-p "\\(s\\|x\\|z\\|ch\\|sh\\)\\'" w) (concat w "es"))
     ((string-match-p "[^aeiou]y\\'" w) (concat (substring w 0 -1) "ies"))
     (t (concat w "s")))))

(defun laravel-symbol-to-snake (sym)
  "Convert Lisp symbol SYM (e.g. `email-verified-at') to snake_case string."
  (replace-regexp-in-string "-" "_" (symbol-name sym)))

(defun laravel-snake-to-symbol (str)
  "Convert snake_case STR to Lisp kebab-case symbol."
  (intern (replace-regexp-in-string "_" "-" str)))

(defun laravel-path (relative &optional app)
  "Resolve RELATIVE path under APP's base-path."
  (let ((base (laravel-app-base-path (laravel-app app))))
    (expand-file-name relative base)))

(defun laravel-non-blank (val &optional default)
  "Trim string VAL and return DEFAULT when VAL is nil or blank."
  (let ((trimmed (and (stringp val) (string-trim val))))
    (cond
     ((null val) default)
     ((stringp val) (if (string-empty-p trimmed) default trimmed))
     (t val))))

(defun laravel--plist-fetch (plist kw snake-kw default)
  "Fetch KW or SNAKE-KW from PLIST, returning DEFAULT if missing or nil."
  (let ((v1 (plist-get plist kw))
        (v2 (and snake-kw (plist-get plist snake-kw))))
    (cond
     ((not (null v1)) v1)
     ((not (null v2)) v2)
     (t default))))

(defmacro laravel-let-plist (bindings plist-expr &rest body)
  "Bind variables in BINDINGS from PLIST-EXPR and evaluate BODY.
Each binding may be `SYM', `(SYM DEFAULT)', or `(SYM :KEY DEFAULT)'."
  (declare (indent 2) (debug (sexp form body)))
  (let ((pl-sym (gensym "plist-")))
    `(let* ((,pl-sym ,plist-expr)
            ,@(mapcar
               (lambda (b)
                 (cond
                  ((symbolp b)
                   (let* ((name (symbol-name b))
                          (kw (intern (concat ":" name)))
                          (skw (intern (concat ":" (replace-regexp-in-string "-" "_" name)))))
                     `(,b (laravel--plist-fetch ,pl-sym ,kw ,(unless (eq kw skw) skw) nil))))
                  ((and (consp b) (= (length b) 2) (keywordp (cadr b)))
                   `(,(car b) (laravel--plist-fetch ,pl-sym ,(cadr b) nil nil)))
                  ((and (consp b) (= (length b) 2))
                   (let* ((sym (car b))
                          (def (cadr b))
                          (name (symbol-name sym))
                          (kw (intern (concat ":" name)))
                          (skw (intern (concat ":" (replace-regexp-in-string "-" "_" name)))))
                     `(,sym (laravel--plist-fetch ,pl-sym ,kw ,(unless (eq kw skw) skw) ,def))))
                  ((and (consp b) (>= (length b) 3))
                   `(,(car b) (laravel--plist-fetch ,pl-sym ,(nth 1 b) nil ,(nth 2 b))))
                  (t b)))
               bindings))
       ,@body)))

;;; Logging

(defun laravel-log (level fmt &rest args)
  "Log formatted message at LEVEL (info, warn, error, debug)."
  (let ((msg (apply #'format fmt args))
        (ts (laravel-now-iso)))
    (when (or (not laravel-current-app)
              (laravel-app-debug laravel-current-app)
              (memq level '(warn error)))
      (message "[%s] [%s] %s" ts (upcase (symbol-name level)) msg))))

(provide 'laravel-core)
;;; laravel-core.el ends here
