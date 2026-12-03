;;; laravel-features.el --- Feature flags (Pennant) and testable subprocesses -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Friends of Emacs-PHP development
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Provides Pennant-style per-scope/user feature flags (`laravel-define-feature',
;; `laravel-feature-active-p', `laravel-feature-activate',
;; `laravel-feature-deactivate') and testable subprocess execution
;; (`laravel-process-run', `laravel-fake-processes').

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'laravel-core)
(require 'laravel-auth)

;;; Feature Flags (Pennant-style)

(defvar laravel--global-features (make-hash-table :test 'eq)
  "Global registry of feature flag resolver functions.")

(defun laravel--feature-store (&optional app)
  "Return the `(DEFINITIONS . VALUES)' cons stored on APP."
  (let* ((a (laravel-app app))
         (existing (laravel-config 'features.store nil a)))
    (or existing
        (let ((pair (cons (make-hash-table :test 'eq)
                          (make-hash-table :test 'equal))))
          (laravel-config-set 'features.store pair a)
          pair))))

(defun laravel--feature-scope-key (scope)
  "Serialize feature SCOPE (nil, user plist, or scalar) into a cache key."
  (cond
   ((null scope) "__global__")
   ((and (listp scope) (keywordp (car scope)))
    (format "%s:%s"
            (or (plist-get scope :_model) 'record)
            (or (plist-get scope :id) (sxhash scope))))
   (t (format "%S" scope))))

(defun laravel-define-feature (name resolver &optional app)
  "Define feature flag NAME resolved by RESOLVER `(fn scope)'."
  (puthash name resolver laravel--global-features)
  (when (or app laravel-current-app)
    (puthash name resolver (car (laravel--feature-store (or app laravel-current-app)))))
  name)

(defun laravel-feature-value (name &optional scope app)
  "Resolve and cache feature flag NAME for SCOPE (default current auth user)."
  (let* ((a (laravel-app app))
         (eff-scope (or scope (and laravel-current-request (laravel-auth-user))))
         (store (laravel--feature-store a))
         (defs (car store))
         (vals (cdr store))
         (ckey (cons name (laravel--feature-scope-key eff-scope)))
         (cached (gethash ckey vals :missing)))
    (if (not (eq cached :missing))
        cached
      (let* ((fn (or (gethash name defs)
                     (gethash name laravel--global-features)
                     (signal 'laravel-error
                             (list (format "Undefined feature flag: %S" name)))))
             (resolved (funcall fn eff-scope)))
        (puthash ckey resolved vals)
        resolved))))

(defun laravel-feature-active-p (name &optional scope app)
  "Return non-nil if feature flag NAME is active for SCOPE."
  (not (null (laravel-feature-value name scope app))))

(defun laravel-feature-activate (name &optional scope value app)
  "Explicitly activate feature NAME for SCOPE with VALUE (default t)."
  (let* ((a (laravel-app app))
         (eff-scope (or scope (and laravel-current-request (laravel-auth-user))))
         (vals (cdr (laravel--feature-store a)))
         (val (if (null value) t value)))
    (puthash (cons name (laravel--feature-scope-key eff-scope)) val vals)
    val))

(defun laravel-feature-deactivate (name &optional scope app)
  "Explicitly deactivate feature NAME for SCOPE."
  (let* ((a (laravel-app app))
         (eff-scope (or scope (and laravel-current-request (laravel-auth-user))))
         (vals (cdr (laravel--feature-store a))))
    (puthash (cons name (laravel--feature-scope-key eff-scope)) nil vals)
    nil))

(defun laravel-feature-purge (&optional name app)
  "Clear cached feature values for NAME (or all features if nil) on APP."
  (let ((vals (cdr (laravel--feature-store app))))
    (if (null name)
        (clrhash vals)
      (let (keys)
        (maphash (lambda (k _) (when (eq (car k) name) (push k keys))) vals)
        (dolist (k keys) (remhash k vals))))))

;;; Testable Subprocess Execution (`Process::run' / `Process::fake')

(defun laravel-fake-process-result (&optional stdout stderr exit-code)
  "Construct a fake process result plist with STDOUT, STDERR, and EXIT-CODE."
  (let ((code (or exit-code 0)))
    (list :exit_code code
          :stdout (or stdout "")
          :stderr (or stderr "")
          :ok (= code 0))))

(defun laravel-fake-processes (&optional stubs app)
  "Intercept `laravel-process-run' calls on APP using STUBS `(PATTERN . RESULT)'."
  (let* ((a (laravel-app app))
         (norm (or stubs `(("*" . ,(laravel-fake-process-result "" "" 0)))))
         (state (list :stubs norm :recorded nil)))
    (puthash 'processes state (laravel-app-fakes a))
    state))

(defun laravel--match-process-stub (stubs cmd-str)
  "Find matching stub in STUBS for command string CMD-STR."
  (cl-find-if
   (lambda (pair)
     (let ((re (concat "\\`"
                       (mapconcat #'regexp-quote (split-string (car pair) "*") ".*")
                       "\\'")))
       (string-match-p re cmd-str)))
   stubs))

(defun laravel-process-run (command &rest opts)
  "Execute external COMMAND (list of args or string) with `:cwd' and `:input'.
Returns plist `(:command LIST :exit_code INT :stdout STR :stderr STR :ok BOOL)'."
  (let* ((argv (if (listp command) command (split-string-and-unquote command)))
         (cmd-str (string-join argv " "))
         (fake-state (and laravel-current-app
                          (gethash 'processes (laravel-app-fakes laravel-current-app)))))
    (if (consp fake-state)
        (let* ((matched (laravel--match-process-stub (plist-get fake-state :stubs) cmd-str))
               (spec (if matched (cdr matched) (laravel-fake-process-result "" "" 0)))
               (base (cond
                      ((functionp spec) (funcall spec argv opts))
                      ((stringp spec) (laravel-fake-process-result spec "" 0))
                      (t spec)))
               (res (plist-put (copy-sequence base) :command argv)))
          (plist-put fake-state :recorded
                     (append (plist-get fake-state :recorded) (list res)))
          res)
      (let ((default-directory (or (plist-get opts :cwd) default-directory))
            (stdin-str (plist-get opts :input))
            (err-file (make-temp-file "laravel-proc-err-")))
        (unwind-protect
            (with-temp-buffer
              (let* ((code (if stdin-str
                               (let ((in-buf (current-buffer)))
                                 (with-temp-buffer
                                   (insert stdin-str)
                                   (apply #'call-process-region
                                          (point-min) (point-max)
                                          (car argv) nil (list in-buf err-file) nil
                                          (cdr argv))))
                             (apply #'call-process
                                    (car argv) nil (list t err-file) nil (cdr argv))))
                     (stdout (buffer-string))
                     (stderr (with-temp-buffer
                               (insert-file-contents err-file)
                               (buffer-string))))
                (list :command argv
                      :exit_code code
                      :stdout stdout
                      :stderr stderr
                      :ok (equal code 0))))
          (when (file-exists-p err-file)
            (delete-file err-file)))))))

(provide 'laravel-features)
;;; laravel-features.el ends here
