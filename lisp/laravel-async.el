;;; laravel-async.el --- Events, listeners, queued jobs, and task scheduler -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Friends of Emacs-PHP development
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Provides event dispatching & listeners (`laravel-listen', `laravel-dispatch'),
;; queued jobs (`laravel-defjob', `laravel-dispatch-job', `laravel-queue-work')
;; supporting sync, memory, and database drivers, and scheduled tasks backed
;; by `laravel-now-unix' or live Emacs `run-at-time' timers.

;;; Code:

(require 'cl-lib)
(require 'laravel-core)
(require 'laravel-db)

;;; Events & Listeners

(defun laravel-listen (event-sym fn &optional app)
  "Register listener FN `(fn payload)' for EVENT-SYM on APP."
  (let* ((a (laravel-app app))
         (tbl (laravel-app-event-listeners a))
         (cur (gethash event-sym tbl)))
    (puthash event-sym (append cur (list fn)) tbl)
    fn))

(defun laravel-dispatch (event-sym &optional payload app)
  "Dispatch EVENT-SYM with PAYLOAD to registered listeners (or record if faked)."
  (let* ((a (laravel-app app))
         (fake (gethash 'events (laravel-app-fakes a))))
    (if fake
        (puthash 'events (append (if (eq fake t) nil fake)
                                 (list (cons event-sym payload)))
                 (laravel-app-fakes a))
      (dolist (fn (gethash event-sym (laravel-app-event-listeners a)))
        (funcall fn payload)))
    payload))

;;; Queued Jobs

(defvar laravel--registered-jobs (make-hash-table :test 'eq)
  "Global registry of job handlers defined via `laravel-defjob'.")

(defmacro laravel-defjob (name params &rest body)
  "Define a background job NAME accepting PARAMS and executing BODY."
  (declare (indent 2) (debug (&define name lambda-list def-body)))
  (let ((fn-sym (intern (format "%s--run" name))))
    `(progn
       (defun ,fn-sym ,params ,@body)
       (puthash ',name #',fn-sym laravel--registered-jobs)
       ',name)))

(defun laravel--run-job-now (job-sym args app)
  "Execute JOB-SYM with ARGS inside APP."
  (let ((fn (or (gethash job-sym (laravel-app-queue-jobs app))
                (gethash job-sym laravel--registered-jobs)
                (and (fboundp job-sym) (symbol-function job-sym)))))
    (unless fn
      (signal 'laravel-error (list (format "Unknown queued job: %S" job-sym))))
    (laravel-with-app app
      (apply fn args))))

(defun laravel-dispatch-job (job-sym &optional args app)
  "Dispatch JOB-SYM with ARGS list onto APP's queue."
  (let* ((a (laravel-app app))
         (fake (gethash 'queue (laravel-app-fakes a))))
    (cond
     (fake
      (puthash 'queue (append (if (eq fake t) nil fake)
                              (list (cons job-sym args)))
               (laravel-app-fakes a)))
     ((eq (laravel-app-queue-driver a) 'sync)
      (laravel--run-job-now job-sym args a))
     ((eq (laravel-app-queue-driver a) 'database)
      (laravel-db-execute
       "INSERT INTO jobs (queue, payload, attempts, available_at, created_at) VALUES (?, ?, 0, ?, ?)"
       (list "default"
             (prin1-to-string (cons job-sym args))
             (laravel-now-unix)
             (laravel-now-unix))
       a))
     (t
      (setf (laravel-app-queue-pending a)
            (append (laravel-app-queue-pending a)
                    (list (cons job-sym args))))))))

(defun laravel-queue-work (&optional max-jobs app)
  "Process pending queued jobs on APP (up to MAX-JOBS if non-nil). Returns count."
  (let* ((a (laravel-app app))
         (processed 0))
    (if (eq (laravel-app-queue-driver a) 'database)
        (let ((rows (laravel-db-select
                     (format "SELECT id, payload FROM jobs WHERE available_at <= ? ORDER BY id ASC%s"
                             (if max-jobs (format " LIMIT %d" max-jobs) ""))
                     (list (laravel-now-unix))
                     a)))
          (dolist (row rows)
            (let* ((entry (car (read-from-string (plist-get row :payload))))
                   (job-sym (car entry))
                   (args (cdr entry)))
              (laravel--run-job-now job-sym args a)
              (laravel-db-execute "DELETE FROM jobs WHERE id = ?" (list (plist-get row :id)) a)
              (cl-incf processed))))
      (while (and (laravel-app-queue-pending a)
                  (or (null max-jobs) (< processed max-jobs)))
        (let* ((entry (pop (laravel-app-queue-pending a))))
          (laravel--run-job-now (car entry) (cdr entry) a)
          (cl-incf processed))))
    processed))

;;; Task Scheduler

(defun laravel-schedule-task (name interval-seconds fn &optional app)
  "Register a recurring scheduled task NAME every INTERVAL-SECONDS running FN."
  (let* ((a (laravel-app app))
         (task (list :name name
                     :interval interval-seconds
                     :fn fn
                     :last-run nil)))
    (setf (laravel-app-schedule-tasks a)
          (append (laravel-app-schedule-tasks a) (list task)))
    task))

(defun laravel-schedule-run (&optional app)
  "Run due scheduled tasks on APP using `laravel-now-unix'.
Returns the list of task names executed."
  (let* ((a (laravel-app app))
         (now (laravel-now-unix))
         (ran nil))
    (laravel-with-app a
      (dolist (task (laravel-app-schedule-tasks a))
        (let ((last (plist-get task :last-run))
              (interval (plist-get task :interval)))
          (when (or (null last) (>= (- now last) interval))
            (funcall (plist-get task :fn))
            (plist-put task :last-run now)
            (push (plist-get task :name) ran)))))
    (nreverse ran)))

(defvar laravel--schedule-timer nil
  "Active Emacs timer for `laravel-schedule-start-daemon'.")

(defun laravel-schedule-start-daemon (&optional app)
  "Start an Emacs native timer checking scheduled tasks every second."
  (let ((a (laravel-app app)))
    (when (timerp laravel--schedule-timer)
      (cancel-timer laravel--schedule-timer))
    (setq laravel--schedule-timer
          (run-at-time 1 1 (lambda () (laravel-schedule-run a))))))

(defun laravel-schedule-stop-daemon ()
  "Stop the active Emacs scheduler timer."
  (interactive)
  (when (timerp laravel--schedule-timer)
    (cancel-timer laravel--schedule-timer)
    (setq laravel--schedule-timer nil)))

(provide 'laravel-async)
;;; laravel-async.el ends here
