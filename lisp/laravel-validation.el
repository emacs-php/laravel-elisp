;;; laravel-validation.el --- Declarative request and data validation -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Friends of Emacs-PHP development
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Provides declarative validation rules (`laravel-validate') returning
;; normalized plists or signaling `laravel-validation-error' with field
;; error lists suitable for JSON 422 responses and Inertia flash errors.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'laravel-core)
(require 'laravel-http)

(defun laravel--blank-p (val)
  "Return non-nil if VAL is nil or a whitespace-only string."
  (or (null val)
      (and (stringp val) (string-empty-p (string-trim val)))))

(defun laravel--rule-check (field val rule all-data)
  "Validate FIELD's VAL against a single RULE using ALL-DATA.
Returns `(OK-P . ERROR-MSG-OR-COERCED-VAL)'."
  (cond
   ((eq rule :required)
    (if (laravel--blank-p val)
        (cons nil (format "The %s field is required." field))
      (cons t val)))
   ((eq rule :nullable)
    (cons t val))
   ((eq rule :string)
    (if (or (null val) (stringp val))
        (cons t val)
      (cons nil (format "The %s field must be a string." field))))
   ((eq rule :integer)
    (cond
     ((null val) (cons t nil))
     ((integerp val) (cons t val))
     ((and (stringp val) (string-match-p "\\`-?[0-9]+\\'" (string-trim val)))
      (cons t (string-to-number (string-trim val))))
     (t (cons nil (format "The %s field must be an integer." field)))))
   ((eq rule :boolean)
    (cond
     ((null val) (cons t nil))
     ((memq val '(t :json-false)) (cons t (eq val t)))
     ((member val '("true" "1" "on" "yes")) (cons t t))
     ((member val '("false" "0" "off" "no")) (cons t nil))
     (t (cons nil (format "The %s field must be true or false." field)))))
   ((eq rule :email)
    (if (or (laravel--blank-p val)
            (and (stringp val)
                 (string-match-p "\\`[^@ \t\n]+@[^@ \t\n]+\\.[^@ \t\n]+\\'" val)))
        (cons t val)
      (cons nil (format "The %s field must be a valid email address." field))))
   ((and (consp rule) (eq (car rule) :min))
    (let ((n (cadr rule)))
      (cond
       ((null val) (cons t nil))
       ((stringp val)
        (if (>= (length val) n)
            (cons t val)
          (cons nil (format "The %s field must be at least %d characters." field n))))
       ((numberp val)
        (if (>= val n)
            (cons t val)
          (cons nil (format "The %s field must be at least %s." field n))))
       (t (cons t val)))))
   ((and (consp rule) (eq (car rule) :max))
    (let ((n (cadr rule)))
      (cond
       ((null val) (cons t nil))
       ((stringp val)
        (if (<= (length val) n)
            (cons t val)
          (cons nil (format "The %s field may not be greater than %d characters." field n))))
       ((numberp val)
        (if (<= val n)
            (cons t val)
          (cons nil (format "The %s field may not be greater than %s." field n))))
       (t (cons t val)))))
   ((and (consp rule) (eq (car rule) :in))
    (let ((choices (cdr rule)))
      (if (or (null val) (member val choices))
          (cons t val)
        (cons nil (format "The selected %s is invalid." field)))))
   ((and (consp rule) (eq (car rule) :regex))
    (let ((re (cadr rule)))
      (if (or (null val) (and (stringp val) (string-match-p re val)))
          (cons t val)
        (cons nil (format "The %s field format is invalid." field)))))
   ((eq rule :confirmed)
    (let* ((conf-key (intern (format "%s_confirmation" field)))
           (conf-val (laravel--lookup-plist-or-alist all-data conf-key)))
      (if (equal val conf-val)
          (cons t val)
        (cons nil (format "The %s field confirmation does not match." field)))))
   ((functionp rule)
    (let ((err (funcall rule val all-data)))
      (if err
          (cons nil (if (stringp err) err (format "The %s field is invalid." field)))
        (cons t val))))
   (t (cons t val))))

(defun laravel-validate (source rules)
  "Validate SOURCE (a `laravel-request', plist, or alist) against RULES.
RULES is a list of `(FIELD . RULE-LIST)' entries.
Returns a plist of validated fields, or signals `laravel-validation-error'."
  (let* ((data (if (laravel-request-p source)
                   (or (laravel-request-parsed source)
                       (let (pl)
                         (dolist (kv (laravel-request-query source))
                           (setq pl (plist-put pl (intern (concat ":" (car kv))) (cdr kv))))
                         pl))
                 source))
         (validated nil)
         (errors nil))
    (dolist (spec rules)
      (let* ((field (car spec))
             (rule-list (cdr spec))
             (field-name (if (symbolp field) (symbol-name field) field))
             (kw (intern (concat ":" field-name)))
             (val (laravel--lookup-plist-or-alist data field))
             (nullable-p (memq :nullable rule-list))
             (field-errs nil)
             (cur-val val))
        (if (and nullable-p (laravel--blank-p cur-val))
            (setq validated (plist-put validated kw nil))
          (dolist (rule rule-list)
            (let ((res (laravel--rule-check field-name cur-val rule data)))
              (if (car res)
                  (setq cur-val (cdr res))
                (push (cdr res) field-errs))))
          (if field-errs
              (push (cons field-name (nreverse field-errs)) errors)
            (setq validated (plist-put validated kw cur-val))))))
    (if errors
        (signal 'laravel-validation-error
                (list 422 (nreverse errors) nil))
      validated)))

(provide 'laravel-validation)
;;; laravel-validation.el ends here
