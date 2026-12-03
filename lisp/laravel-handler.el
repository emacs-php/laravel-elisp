;;; laravel-handler.el --- Declarative HTTP handler macro with extractors -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Friends of Emacs-PHP development
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Provides `laravel-defhandler' to eliminate repetitive request boilerplate:
;; route model binding, parent-child ownership checks, auth/policy checks,
;; declarative validation, and local plist destructuring.

;;; Code:

(require 'cl-lib)
(require 'laravel-core)
(require 'laravel-http)
(require 'laravel-validation)
(require 'laravel-model)
(require 'laravel-auth)

(defun laravel--expand-route-model-spec (req-sym spec)
  "Expand a `:route-models' entry SPEC into `(BINDING-FORM . GUARD-FORMS)'."
  (let* ((var (nth 0 spec))
         (model (nth 1 spec))
         (opts (nthcdr 2 spec))
         (param (or (plist-get opts :param) var))
         (belongs (plist-get opts :belongs-to))
         (guards nil))
    (when belongs
      (let* ((parent-var (nth 0 belongs))
             (fk (nth 1 belongs))
             (owner-key (or (nth 2 belongs) :id))
             (fk-kw (if (keywordp fk)
                        fk
                      (intern (concat ":" (laravel-symbol-to-snake fk)))))
             (ok-kw (if (keywordp owner-key)
                        owner-key
                      (intern (concat ":" (laravel-symbol-to-snake owner-key))))))
        (push `(unless (equal (plist-get ,var ,fk-kw)
                              (plist-get ,parent-var ,ok-kw))
                 (laravel-abort 404 (format "%s does not belong to %s" ',model ',parent-var)))
              guards)))
    (cons `(,var (laravel-from-route ',model ',param ,req-sym))
          (nreverse guards))))

(defun laravel--normalize-validate-expr (rules-spec)
  "Normalize `:validate' RULES-SPEC (accepting either raw rules or quoted expr)."
  (if (and (consp rules-spec)
           (memq (car rules-spec) '(quote \` list cons append)))
      rules-spec
    `',rules-spec))

(defmacro laravel-defhandler (name arglist &rest body)
  "Define an HTTP handler function NAME taking ARGLIST `(REQ)' and BODY.
Before BODY, an optional docstring and an optional extractor spec plist may
appear in either order.  Supported spec keys:
  :auth          Non-nil to require an authenticated user (401 otherwise)
  :inject        List of `SYM' or `(VAR SERVICE-SYM)' container injections
  :route-models  List of `(VAR MODEL &key param belongs-to)' bindings
  :authorize     `(ABILITY SUBJECT)' or list of `(ABILITY SUBJECT)' checks
  :validate      Validation rules passed to `laravel-validate'
  :input-var     Symbol bound to validated plist (default `input')
  :bind          List of `laravel-let-plist' bindings extracted from input"
  (declare (indent 2) (doc-string 3))
  (let ((req-sym (or (car arglist) 'req))
        (doc nil)
        (spec nil)
        (rest body))
    ;; Allow docstring and spec plist in either order
    (dotimes (_ 2)
      (cond
       ((and (null doc) (stringp (car rest)) (cdr rest))
        (setq doc (pop rest)))
       ((and (null spec) (consp (car rest)) (keywordp (caar rest)))
        (setq spec (pop rest)))))
    (let* ((auth-req (plist-get spec :auth))
           (inject-specs (plist-get spec :inject))
           (rm-specs (plist-get spec :route-models))
           (authz-spec (plist-get spec :authorize))
           (val-spec (plist-get spec :validate))
           (input-var (or (plist-get spec :input-var) 'input))
           (bind-spec (plist-get spec :bind))
           (inject-bindings
            (mapcar (lambda (s)
                      (if (consp s)
                          `(,(car s) (laravel-make ',(cadr s)))
                        `(,s (laravel-make ',s))))
                    inject-specs))
           (rm-expanded (mapcar (lambda (s) (laravel--expand-route-model-spec req-sym s))
                                rm-specs))
           (rm-bindings (mapcar #'car rm-expanded))
           (rm-guards (apply #'append (mapcar #'cdr rm-expanded)))
           (authz-forms
            (when authz-spec
              (let ((items (if (symbolp (car authz-spec))
                               (list authz-spec)
                             authz-spec)))
                (mapcar (lambda (pair)
                          `(laravel-authorize ',(car pair) ,(cadr pair)))
                        items))))
           (inner-body rest))
      (when bind-spec
        (setq inner-body
              `((laravel-let-plist ,bind-spec ,input-var
                  ,@inner-body))))
      (when val-spec
        (setq inner-body
              `((let ((,input-var (laravel-validate ,req-sym
                                                    ,(laravel--normalize-validate-expr val-spec))))
                  (ignore ,input-var)
                  ,@inner-body))))
      (when authz-forms
        (setq inner-body (append authz-forms inner-body)))
      (when rm-guards
        (setq inner-body (append rm-guards inner-body)))
      (when rm-bindings
        (setq inner-body `((let* ,rm-bindings ,@inner-body))))
      (when inject-bindings
        (setq inner-body `((let* ,inject-bindings ,@inner-body))))
      (when auth-req
        (setq inner-body
              (cons `(unless (laravel-auth-check ,req-sym)
                       (laravel-abort 401 "Unauthenticated."))
                    inner-body)))
      `(defun ,name (,req-sym)
         ,@(when doc (list doc))
         (ignore ,req-sym)
         ,@inner-body))))

(provide 'laravel-handler)
;;; laravel-handler.el ends here
