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
