;;; laravel-async.el --- Events, resilient queues, job chains, and scheduler -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Friends of Emacs-PHP development
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Provides event dispatching (`laravel-listen', `laravel-dispatch'),
;; resilient queued jobs (`laravel-defjob', `laravel-dispatch-job',
;; `laravel-dispatch-chain', `laravel-queue-work', `laravel-queue-retry')
;; with `:tries', `:backoff', and `failed_jobs' persistence, plus scheduled
;; tasks backed by `laravel-now-unix' or live Emacs timers.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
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

;;; Queued Jobs, Retries, Failed Jobs & Chains

(defvar laravel--registered-jobs (make-hash-table :test 'eq)
  "Global registry of job descriptors defined via `laravel-defjob'.")

(defun laravel-jobs-create-table ()
  "Create the `jobs' database queue table if missing."
  (laravel-schema-create 'jobs
    (lambda (table)
      (laravel-bp-id table)
      (laravel-bp-string table 'queue :default "default")
      (laravel-bp-text table 'payload)
      (laravel-bp-integer table 'attempts :default 0)
      (laravel-bp-integer table 'available_at)
      (laravel-bp-integer table 'created_at))))

(defun laravel-failed-jobs-create-table ()
  "Create the `failed_jobs' table if missing."
  (laravel-schema-create 'failed_jobs
    (lambda (table)
      (laravel-bp-id table)
      (laravel-bp-string table 'queue :default "default")
      (laravel-bp-text table 'payload)
      (laravel-bp-text table 'exception)
      (laravel-bp-timestamp table 'failed_at))))

(defmacro laravel-defjob (name params &rest body)
  "Define a background job NAME accepting PARAMS and executing BODY.
An optional plist `(:tries N :backoff SECS-OR-LIST)' may precede BODY."
  (declare (indent 2))
  (let* ((opts (when (and (consp (car body))
                          (keywordp (caar body))
                          (cdr body))
                 (pop body)))
         (tries (or (plist-get opts :tries) 1))
         (backoff (or (plist-get opts :backoff) 0))
         (fn-sym (intern (format "%s--run" name))))
    `(progn
       (defun ,fn-sym ,params ,@body)
       (let ((desc (list :fn #',fn-sym :tries ,tries :backoff ',backoff)))
         (puthash ',name desc laravel--registered-jobs)
         (when laravel-current-app
           (puthash ',name desc (laravel-app-queue-jobs laravel-current-app))))
       ',name)))

(defun laravel--resolve-job-desc (job-sym app)
  "Resolve job descriptor plist `(:fn ... :tries ... :backoff ...)' for JOB-SYM."
  (let ((raw (or (gethash job-sym (laravel-app-queue-jobs app))
                 (gethash job-sym laravel--registered-jobs)
                 (and (fboundp job-sym) (symbol-function job-sym)))))
    (cond
     ((null raw)
      (signal 'laravel-error (list (format "Unknown queued job: %S" job-sym))))
     ((functionp raw)
      (list :fn raw :tries 1 :backoff 0))
     ((listp raw) raw)
     (t (signal 'laravel-error (list (format "Invalid job descriptor: %S" job-sym)))))))

(defun laravel--compute-backoff (backoff attempt)
  "Compute retry delay in seconds from BACKOFF (int or list) for ATTEMPT (1-based)."
  (cond
   ((numberp backoff) backoff)
   ((consp backoff)
    (or (nth (max 0 (1- attempt)) backoff)
        (car (last backoff))
        0))
   (t 0)))

(defun laravel--run-job-now (job-sym args app)
  "Execute JOB-SYM with ARGS inside APP."
  (let ((desc (laravel--resolve-job-desc job-sym app)))
    (laravel-with-app app
      (apply (plist-get desc :fn) args))))

(defun laravel-dispatch-job (job-sym &optional args app opts)
  "Dispatch JOB-SYM with ARGS onto APP's queue (optional `:delay', `:chain')."
  (let* ((a (laravel-app app))
         (fake (gethash 'queue (laravel-app-fakes a)))
         (delay (or (plist-get opts :delay) 0))
         (chain (plist-get opts :chain))
         (envelope (list :job job-sym
                         :args args
                         :chain chain
                         :queue (or (plist-get opts :queue) "default")
                         :attempts 0)))
    (cond
     (fake
      (puthash 'queue (append (if (eq fake t) nil fake)
                              (list (cons job-sym args)))
               (laravel-app-fakes a)))
     ((and (eq (laravel-app-queue-driver a) 'sync) (= delay 0))
      (laravel--run-job-now job-sym args a)
      (dolist (step chain)
        (laravel--run-job-now (car step) (cdr step) a)))
     ((eq (laravel-app-queue-driver a) 'database)
      (laravel-db-execute
       "INSERT INTO jobs (queue, payload, attempts, available_at, created_at) VALUES (?, ?, 0, ?, ?)"
       (list (plist-get envelope :queue)
             (prin1-to-string envelope)
             (+ (laravel-now-unix) delay)
             (laravel-now-unix))
       a))
     (t
      (setf (laravel-app-queue-pending a)
            (append (laravel-app-queue-pending a)
                    (list (plist-put envelope :available_at (+ (laravel-now-unix) delay)))))))))

(defun laravel-dispatch-chain (steps &optional app)
  "Dispatch sequential workflow STEPS `((JOB . ARGS-LIST) ...)' onto APP's queue.
Note each step may be `(JOB ARG1 ARG2 ...)'."
  (when steps
    (let* ((normalized (mapcar (lambda (s) (cons (car s) (cdr s))) steps))
           (first-step (car normalized))
           (rest-steps (cdr normalized)))
      (laravel-dispatch-job (car first-step) (cdr first-step) app
                            (list :chain rest-steps)))))

(defun laravel--record-failed-job (envelope err-msg app)
  "Record exhausted job ENVELOPE with ERR-MSG into `failed_jobs' or memory."
  (let ((payload-str (prin1-to-string envelope))
        (qname (or (plist-get envelope :queue) "default"))
        (now (laravel-now-iso)))
    (if (and (ignore-errors (laravel-schema-has-table-p 'failed_jobs)))
        (laravel-db-execute
         "INSERT INTO failed_jobs (queue, payload, exception, failed_at) VALUES (?, ?, ?, ?)"
         (list qname payload-str err-msg now)
         app)
      (let* ((cur (laravel-config 'queue.failed_jobs nil app))
             (next-id (1+ (length cur))))
        (laravel-config-set
         'queue.failed_jobs
         (append cur (list (list :id next-id
                                 :queue qname
                                 :payload payload-str
                                 :exception err-msg
                                 :failed_at now)))
         app)))))

(defun laravel-failed-jobs (&optional app)
  "Return list of failed job plists on APP."
  (let ((a (laravel-app app)))
    (laravel-with-app a
      (if (ignore-errors (laravel-schema-has-table-p 'failed_jobs))
          (laravel-db-select "SELECT * FROM failed_jobs ORDER BY id ASC" nil a)
        (laravel-config 'queue.failed_jobs nil a)))))

(defun laravel--decode-job-payload (raw)
  "Decode stored payload string or cons RAW into a normalized job envelope plist."
  (let ((parsed (if (stringp raw) (car (read-from-string raw)) raw)))
    (if (and (listp parsed) (keywordp (car parsed)))
        parsed
      ;; Backward compatibility with `(job-sym . args)' payloads
      (list :job (car parsed) :args (cdr parsed) :attempts 0 :queue "default"))))

(defun laravel--execute-envelope-attempt (envelope current-attempts app)
  "Execute one attempt of ENVELOPE (at CURRENT-ATTEMPTS) on APP.
Returns `:done', `(:retry . DELAY)', or `:failed'."
  (let* ((job-sym (plist-get envelope :job))
         (args (plist-get envelope :args))
         (chain (plist-get envelope :chain))
         (desc (laravel--resolve-job-desc job-sym app))
         (max-tries (max 1 (or (plist-get desc :tries) 1)))
         (attempt (1+ current-attempts)))
    (condition-case err
        (progn
          (laravel--run-job-now job-sym args app)
          (when chain
            (let ((next (car chain))
                  (rem (cdr chain)))
              (laravel-dispatch-job (car next) (cdr next) app (list :chain rem))))
          :done)
      (error
       (if (< attempt max-tries)
           (cons :retry (laravel--compute-backoff (plist-get desc :backoff) attempt))
         (laravel--record-failed-job
          (plist-put (copy-sequence envelope) :attempts attempt)
          (error-message-string err)
          app)
         :failed)))))

(defun laravel-queue-work (&optional max-jobs app)
  "Process due queued jobs on APP (up to MAX-JOBS if non-nil). Returns count."
  (let* ((a (laravel-app app))
         (now (laravel-now-unix))
         (processed 0))
    (laravel-with-app a
      (if (eq (laravel-app-queue-driver a) 'database)
          (let ((rows (laravel-db-select
                       (format "SELECT id, payload, attempts FROM jobs WHERE available_at <= ? ORDER BY id ASC%s"
                               (if max-jobs (format " LIMIT %d" max-jobs) ""))
                       (list now)
                       a)))
            (dolist (row rows)
              (let* ((id (plist-get row :id))
                     (attempts (or (plist-get row :attempts) 0))
                     (env (laravel--decode-job-payload (plist-get row :payload)))
                     (outcome (laravel--execute-envelope-attempt env attempts a)))
                (pcase outcome
                  ((or :done :failed)
                   (laravel-db-execute "DELETE FROM jobs WHERE id = ?" (list id) a))
                  (`(:retry . ,delay)
                   (laravel-db-execute
                    "UPDATE jobs SET attempts = ?, available_at = ? WHERE id = ?"
                    (list (1+ attempts) (+ (laravel-now-unix) delay) id)
                    a)))
                (cl-incf processed))))
        (let ((remaining nil)
              (rescheduled nil))
          (dolist (item (laravel-app-queue-pending a))
            (let* ((env (laravel--decode-job-payload item))
                   (avail (or (plist-get env :available_at) 0))
                   (attempts (or (plist-get env :attempts) 0)))
              (if (and (<= avail now)
                       (or (null max-jobs) (< processed max-jobs)))
                  (let ((outcome (laravel--execute-envelope-attempt env attempts a)))
                    (when (and (consp outcome) (eq (car outcome) :retry))
                      (push (plist-put
                             (plist-put (copy-sequence env) :attempts (1+ attempts))
                             :available_at (+ (laravel-now-unix) (cdr outcome)))
                            rescheduled))
                    (cl-incf processed))
                (push env remaining))))
          (setf (laravel-app-queue-pending a)
                (append (nreverse remaining) (nreverse rescheduled))))))
    processed))

(defun laravel-queue-retry (&optional id-or-all app)
  "Re-dispatch failed job ID-OR-ALL (`all' or nil retries all) onto APP's queue."
  (let* ((a (laravel-app app))
         (all-p (or (null id-or-all) (eq id-or-all 'all) (equal id-or-all "all")))
         (target-id (and (not all-p)
                         (if (stringp id-or-all) (string-to-number id-or-all) id-or-all)))
         (retried 0))
    (laravel-with-app a
      (if (ignore-errors (laravel-schema-has-table-p 'failed_jobs))
          (let ((rows (if all-p
                          (laravel-db-select "SELECT * FROM failed_jobs ORDER BY id ASC" nil a)
                        (laravel-db-select "SELECT * FROM failed_jobs WHERE id = ?"
                                           (list target-id) a))))
            (dolist (r rows)
              (let ((env (laravel--decode-job-payload (plist-get r :payload))))
                (laravel-dispatch-job (plist-get env :job)
                                      (plist-get env :args)
                                      a
                                      (list :chain (plist-get env :chain)
                                            :queue (plist-get env :queue)))
                (laravel-db-execute "DELETE FROM failed_jobs WHERE id = ?"
                                    (list (plist-get r :id)) a)
                (cl-incf retried))))
        (let ((cur (laravel-config 'queue.failed_jobs nil a))
              (kept nil))
          (dolist (r cur)
            (if (or all-p (equal (plist-get r :id) target-id))
                (let ((env (laravel--decode-job-payload (plist-get r :payload))))
                  (laravel-dispatch-job (plist-get env :job)
                                        (plist-get env :args)
                                        a
                                        (list :chain (plist-get env :chain)
                                              :queue (plist-get env :queue)))
                  (cl-incf retried))
              (push r kept)))
          (laravel-config-set 'queue.failed_jobs (nreverse kept) a))))
    retried))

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
