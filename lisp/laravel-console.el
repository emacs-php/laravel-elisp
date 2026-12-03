;;; laravel-console.el --- Artisan console commands for Emacs M-x and CLI -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Friends of Emacs-PHP development
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Provides `laravel-defcommand' for defining Artisan-style commands that
;; work both interactively inside Emacs (`M-x laravel-artisan') and from
;; the command line (`./bin/laravel <command>').

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'laravel-core)
(require 'laravel-http)
(require 'laravel-routing)
(require 'laravel-db)
(require 'laravel-async)

(defvar laravel--registered-commands (make-hash-table :test 'equal)
  "Global registry of Artisan console commands.")

(defvar laravel-console-output-fn nil
  "When bound, function `(fn line)' receiving console output lines.")

(defun laravel-console-line (fmt &rest args)
  "Write a formatted line FMT with ARGS to the active console output."
  (let ((msg (apply #'format fmt args)))
    (if laravel-console-output-fn
        (funcall laravel-console-output-fn msg)
      (if noninteractive
          (princ (concat msg "\n"))
        (let ((buf (get-buffer-create "*Laravel Console*")))
          (with-current-buffer buf
            (goto-char (point-max))
            (insert msg "\n")))))))

(defun laravel-console-info (fmt &rest args)
  "Write an INFO line to the console."
  (apply #'laravel-console-line (concat "[INFO] " fmt) args))

(defun laravel-console-success (fmt &rest args)
  "Write an OK/success line to the console."
  (apply #'laravel-console-line (concat "[OK] " fmt) args))

(defun laravel-console-warn (fmt &rest args)
  "Write a WARN line to the console."
  (apply #'laravel-console-line (concat "[WARN] " fmt) args))

(defun laravel-console-error (fmt &rest args)
  "Write an ERROR line to the console."
  (apply #'laravel-console-line (concat "[ERROR] " fmt) args))

(defmacro laravel-defcommand (name description params &rest body)
  "Define an Artisan command NAME with DESCRIPTION, PARAMS, and BODY."
  (declare (indent 3) (debug (&define stringp stringp lambda-list def-body)))
  (let ((fn-sym (intern (format "laravel-cmd-%s"
                                (replace-regexp-in-string "[:_]" "-" name)))))
    `(progn
       (defun ,fn-sym ,params
         ,description
         ,@body)
       (puthash ,name
                (list :name ,name
                      :description ,description
                      :fn #',fn-sym)
                laravel--registered-commands)
       ',fn-sym)))

(defun laravel-all-commands (&optional app)
  "Return sorted list of all registered command descriptors for APP."
  (let ((merged (make-hash-table :test 'equal)))
    (maphash (lambda (k v) (puthash k v merged)) laravel--registered-commands)
    (when (and app (laravel-app-commands app))
      (maphash (lambda (k v) (puthash k v merged)) (laravel-app-commands app)))
    (let (list-out)
      (maphash (lambda (_k v) (push v list-out)) merged)
      (sort list-out (lambda (a b)
                       (string< (plist-get a :name) (plist-get b :name)))))))

(defun laravel-run-command (name &optional args app)
  "Execute Artisan command NAME with ARGS list in context of APP."
  (let* ((a (laravel-app app))
         (entry (or (and (laravel-app-commands a)
                         (gethash name (laravel-app-commands a)))
                    (gethash name laravel--registered-commands))))
    (unless entry
      (signal 'laravel-error (list (format "Command `%s' is not defined" name))))
    (laravel-with-app a
      (apply (plist-get entry :fn) args))))

;;; Built-in Artisan Commands

(laravel-defcommand "list" "List all available Artisan commands" ()
  (laravel-console-line "laravel-elisp %s\n" laravel-version)
  (laravel-console-line "Available commands:")
  (dolist (cmd (laravel-all-commands (laravel-app)))
    (laravel-console-line "  %-22s %s"
                          (plist-get cmd :name)
                          (plist-get cmd :description))))

(laravel-defcommand "route:list" "List all registered HTTP routes" ()
  (let ((routes (laravel-route-list (laravel-app))))
    (if (null routes)
        (laravel-console-info "No routes registered.")
      (if noninteractive
          (dolist (r routes)
            (laravel-console-line "%-10s %-28s %-20s [%s]"
                                  (plist-get r :methods)
                                  (plist-get r :uri)
                                  (plist-get r :name)
                                  (plist-get r :group)))
        (let ((buf (get-buffer-create "*Laravel Routes*")))
          (with-current-buffer buf
            (let ((inhibit-read-only t))
              (erase-buffer)
              (insert (format "%-12s %-28s %-20s %-8s %s\n"
                              "METHOD" "URI" "NAME" "GROUP" "HANDLER"))
              (insert (make-string 84 ?-) "\n")
              (dolist (r routes)
                (insert (format "%-12s %-28s %-20s %-8s %s\n"
                                (plist-get r :methods)
                                (plist-get r :uri)
                                (plist-get r :name)
                                (plist-get r :group)
                                (plist-get r :handler)))))
            (special-mode))
          (pop-to-buffer buf))))))

(laravel-defcommand "migrate" "Run all pending database migrations" ()
  (let ((ran (laravel-migrate (laravel-app))))
    (if ran
        (dolist (m ran)
          (laravel-console-success "Migrated: %s" m))
      (laravel-console-info "Nothing to migrate."))))

(laravel-defcommand "migrate:rollback" "Rollback the last database migration batch" ()
  (let ((rolled (laravel-migrate-rollback (laravel-app))))
    (if rolled
        (dolist (m rolled)
          (laravel-console-success "Rolled back: %s" m))
      (laravel-console-info "Nothing to rollback."))))

(laravel-defcommand "migrate:fresh" "Drop all tables and re-run all migrations" ()
  (let ((ran (laravel-migrate-fresh (laravel-app))))
    (laravel-console-success "Dropped all tables and migrated %d migration(s)." (length ran))))

(laravel-defcommand "db:seed" "Seed the database with records" ()
  (let ((app (laravel-app)))
    (dolist (seeder (laravel-app-seeders app))
      (funcall seeder app))
    (laravel-console-success "Database seeding completed successfully.")))

(laravel-defcommand "queue:work" "Process pending jobs on the queue" (&optional max-jobs)
  (let* ((limit (when max-jobs
                  (if (stringp max-jobs) (string-to-number max-jobs) max-jobs)))
         (count (laravel-queue-work limit (laravel-app))))
    (laravel-console-info "Processed %d queued job(s)." count)))

(laravel-defcommand "queue:failed" "List all failed queue jobs" ()
  (let ((failed (laravel-failed-jobs (laravel-app))))
    (if (null failed)
        (laravel-console-info "No failed jobs!")
      (dolist (f failed)
        (laravel-console-line "[%s] %s | %s"
                              (plist-get f :id)
                              (plist-get f :failed_at)
                              (plist-get f :exception))))))

(laravel-defcommand "queue:retry" "Retry a failed queue job (ID or `all')" (&optional id)
  (let ((n (laravel-queue-retry (or id "all") (laravel-app))))
    (laravel-console-success "Pushed %d failed job(s) back onto the queue." n)))

(laravel-defcommand "schedule:run" "Run the scheduled commands that are due" ()
  (let ((ran (laravel-schedule-run (laravel-app))))
    (if ran
        (dolist (name ran)
          (laravel-console-success "Ran scheduled task: %s" name))
      (laravel-console-info "No scheduled tasks are due."))))

(laravel-defcommand "serve" "Serve the application on the Emacs HTTP server" (&optional port host)
  (let ((p (cond
            ((integerp port) port)
            ((and (stringp port) (not (string-empty-p port))) (string-to-number port))
            (t 8000)))
        (h (or host "127.0.0.1")))
    (laravel-serve :host h :port p :app (laravel-app) :blocking noninteractive)))

;;; Code Generators (`make:*') & Tinker REPL

(defun laravel--prompt-or-arg (val prompt)
  "Return VAL if non-empty string, or prompt interactively via PROMPT."
  (let ((v (or val (unless noninteractive (read-string prompt)))))
    (when (or (null v) (string-empty-p (string-trim v)))
      (signal 'laravel-error (list (format "Missing required argument (%s)" prompt))))
    (string-trim v)))

(defun laravel--write-generated-file (rel-path content)
  "Write generated CONTENT to REL-PATH under active app root."
  (let ((abs (laravel-path rel-path (laravel-app))))
    (when (file-exists-p abs)
      (signal 'laravel-error (list (format "File already exists: %s" rel-path))))
    (make-directory (file-name-directory abs) t)
    (with-temp-file abs
      (insert content))
    (laravel-console-success "Created %s" rel-path)
    abs))

(laravel-defcommand "make:model" "Generate a new Eloquent model and factory" (&optional name)
  (let* ((raw (laravel--prompt-or-arg name "Model name (e.g. comment): "))
         (kebab (downcase (replace-regexp-in-string "_" "-" raw)))
         (snake (replace-regexp-in-string "-" "_" kebab))
         (table (laravel-pluralize snake))
         (rel (format "models/%s.el" snake)))
    (laravel--write-generated-file
     rel
     (format ";;; %s.el --- %s model -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-core)
(require 'laravel-model)

(laravel-defmodel %s
  :table %S)

(laravel-deffactory %s
  (lambda (_seq)
    (list)))

(provide 'app-model-%s)
;;; %s.el ends here
" snake (capitalize kebab) kebab table kebab kebab snake))))

(laravel-defcommand "make:handler" "Generate a new RESTful resource handler" (&optional name)
  (let* ((raw (laravel--prompt-or-arg name "Resource handler name (e.g. comments): "))
         (kebab (downcase (replace-regexp-in-string "_" "-" raw)))
         (snake (replace-regexp-in-string "-" "_" kebab))
         (rel (format "handlers/%s.el" snake)))
    (laravel--write-generated-file
     rel
     (format ";;; %s.el --- Resource handler for %s -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel)

(laravel-defhandler app-%s-index (req)
  \"Display a listing of %s.\"
  (laravel-respond
    :req req
    :json (list :data nil)))

(laravel-defhandler app-%s-show (req)
  \"Display a single %s resource.\"
  (laravel-response-json (list :id (laravel-request-param 'id req))))

(laravel-defhandler app-%s-store (req)
  \"Store a newly created %s.\"
  (laravel-respond-created (list :created t) :req req))

(laravel-defhandler app-%s-update (req)
  \"Update the specified %s.\"
  (laravel-respond-updated (list :updated t) :req req))

(laravel-defhandler app-%s-destroy (req)
  \"Remove the specified %s.\"
  (laravel-respond-deleted :req req))

(provide 'app-handler-%s)
;;; %s.el ends here
" snake kebab kebab kebab kebab kebab kebab kebab kebab kebab kebab kebab kebab snake))))

(laravel-defcommand "make:migration" "Generate a new database migration file" (&optional name)
  (let* ((raw (laravel--prompt-or-arg name "Migration name (e.g. create_comments_table): "))
         (snake (downcase (replace-regexp-in-string "-" "_" raw)))
         (ts (format-time-string "%Y_%m_%d_%H%M%S" (laravel-now) t))
         (slug (format "%s_%s" ts snake))
         (rel (format "database/migrations/%s.el" slug)))
    (laravel--write-generated-file
     rel
     (format ";;; %s.el --- Migration %s -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-db)

(laravel-defmigrations migration-%s
  (%S
   ;; (create-table items (id) (string title) (timestamps))
   ))

(provide 'migration-%s)
;;; %s.el ends here
" slug snake (replace-regexp-in-string "_" "-" slug) slug
(replace-regexp-in-string "_" "-" slug) slug))))

(laravel-defcommand "make:command" "Generate a new Artisan command" (&optional name)
  (let* ((raw (laravel--prompt-or-arg name "Command name (e.g. posts:prune): "))
         (slug (downcase (replace-regexp-in-string "[:_]" "-" raw)))
         (snake (replace-regexp-in-string "-" "_" slug))
         (rel (format "commands/%s.el" snake)))
    (laravel--write-generated-file
     rel
     (format ";;; %s.el --- Artisan command %s -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-console)

(laravel-defcommand %S \"Describe %s command\" ()
  (laravel-console-info \"Running %s...\"))

(provide 'app-command-%s)
;;; %s.el ends here
" snake raw raw raw raw slug snake))))

(laravel-defcommand "make:job" "Generate a new queued job" (&optional name)
  (let* ((raw (laravel--prompt-or-arg name "Job name (e.g. process-export): "))
         (kebab (downcase (replace-regexp-in-string "_" "-" raw)))
         (snake (replace-regexp-in-string "-" "_" kebab))
         (rel (format "jobs/%s.el" snake)))
    (laravel--write-generated-file
     rel
     (format ";;; %s.el --- Queued job %s -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-async)

(laravel-defjob %s (payload)
  (laravel-log 'info \"Running job %s: %%S\" payload))

(provide 'app-job-%s)
;;; %s.el ends here
" snake kebab kebab kebab kebab snake))))

(laravel-defcommand "make:test" "Generate a new ERT feature test" (&optional name)
  (let* ((raw (laravel--prompt-or-arg name "Test name (e.g. comments): "))
         (kebab (downcase (replace-regexp-in-string "_" "-" raw)))
         (base (if (string-suffix-p "-test" kebab) kebab (concat kebab "-test")))
         (rel (format "tests/%s.el" base)))
    (laravel--write-generated-file
     rel
     (format ";;; %s.el --- Feature tests for %s -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'test-helper)

(laravel-deftest %s-example ()
  (thread-first (laravel-test-get \"/\")
                (laravel-assert-ok)))

(provide '%s)
;;; %s.el ends here
" base kebab kebab base base))))

;;;###autoload
(defun laravel-tinker ()
  "Open an interactive Emacs Lisp REPL (`ielm') bound to `laravel-current-app'."
  (interactive)
  (require 'ielm)
  (let ((app (laravel-app)))
    (ielm "*Laravel Tinker*")
    (with-current-buffer "*Laravel Tinker*"
      (setq-local laravel-current-app app))))

(laravel-defcommand "tinker" "Interact with your application in an Emacs REPL" ()
  (if noninteractive
      (laravel-console-info "Use `M-x laravel-tinker' inside Emacs for the interactive REPL.")
    (laravel-tinker)))

;;; Interactive Emacs & CLI Entrypoints

;;;###autoload
(defun laravel-artisan (command-name)
  "Run a Laravel Artisan COMMAND-NAME interactively inside Emacs."
  (interactive
   (let* ((app (or laravel-current-app
                   (signal 'laravel-error '("No active Laravel app; load bootstrap/app.el first"))))
          (cmds (mapcar (lambda (c)
                          (cons (format "%s — %s"
                                        (plist-get c :name)
                                        (plist-get c :description))
                                (plist-get c :name)))
                        (laravel-all-commands app)))
          (choice (completing-read "Artisan command: " cmds nil t)))
     (list (cdr (assoc choice cmds)))))
  (laravel-run-command command-name nil laravel-current-app))

(defun laravel-cli-main (app argv)
  "Execute CLI invocation for APP with ARGV list."
  (let* ((clean-argv (if (equal (car argv) "--") (cdr argv) argv))
         (cmd (or (car clean-argv) "list"))
         (args (cdr clean-argv)))
    (laravel-run-command cmd args app)))

(provide 'laravel-console)
;;; laravel-console.el ends here
