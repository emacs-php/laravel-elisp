;;; laravel-routing.el --- Declarative routing, parameters, and URL generation -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Friends of Emacs-PHP development
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Provides an expressive S-expression routing DSL (`laravel-routes'),
;; dynamic `{param}' path matching, route model binding hooks, route groups,
;; resource route generation, named route URL generation, and `route:list'.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'url-util)
(require 'laravel-core)
(require 'laravel-http)

(cl-defstruct (laravel-route
               (:constructor laravel--make-route)
               (:copier nil))
  "Represents a single registered HTTP route."
  (methods nil)
  (uri "/")
  (group 'web)
  (pattern nil)
  (param-names nil)
  (handler nil)
  (name nil)
  (middleware nil)
  (constraints nil))

(cl-defstruct (laravel-router
               (:constructor laravel-make-router)
               (:copier nil))
  "Stores routes, named route lookups, and fallback handlers."
  (routes nil)
  (named-routes (make-hash-table :test 'eq))
  (fallback nil))

(defvar laravel--current-route-group nil
  "Dynamic state used during `laravel-routes' and `group' expansion.")

(defun laravel--normalize-uri (uri)
  "Ensure URI starts with `/' and has no trailing slash (except root)."
  (let* ((raw (or uri ""))
         (u (replace-regexp-in-string "/+" "/"
                                      (if (string-prefix-p "/" raw) raw (concat "/" raw)))))
    (if (and (> (length u) 1) (string-suffix-p "/" u))
        (substring u 0 -1)
      u)))

(defun laravel--join-uri (prefix uri)
  "Join PREFIX and URI cleanly into a normalized path."
  (let ((p (if (or (null prefix) (string-empty-p prefix) (string= prefix "/"))
               ""
             (laravel--normalize-uri prefix)))
        (u (if (or (null uri) (string-empty-p uri))
               ""
             (laravel--normalize-uri uri))))
    (cond
     ((and (string-empty-p p) (string-empty-p u)) "/")
     ((string-empty-p p) u)
     ((or (string-empty-p u) (string= u "/")) p)
     (t (laravel--normalize-uri (concat p u))))))

(defun laravel--compile-uri (uri &optional constraints)
  "Compile URI with `{param}' placeholders into `(REGEXP . PARAM-SYMBOLS)'."
  (let ((pos 0)
        (re "\\`")
        (params nil))
    (while (string-match "{\\([A-Za-z0-9_-]+\\)\\(\\?\\)?}" uri pos)
      (let* ((start (match-beginning 0))
             (end (match-end 0))
             (pname (match-string 1 uri))
             (optional-p (match-string 2 uri))
             (psym (intern pname))
             (custom-re (cdr (assq psym constraints)))
             (seg-re (or custom-re "[^/]+")))
        (setq re (concat re (regexp-quote (substring uri pos start))))
        (if optional-p
            (setq re (concat re "\\(" seg-re "\\)?"))
          (setq re (concat re "\\(" seg-re "\\)")))
        (push psym params)
        (setq pos end)))
    (setq re (concat re (regexp-quote (substring uri pos)) "\\'"))
    (cons re (nreverse params))))

(defun laravel-router-add (router methods uri handler &rest opts)
  "Register a route on ROUTER for METHODS, URI, and HANDLER with OPTS."
  (let* ((prefix (plist-get laravel--current-route-group :prefix))
         (group-mw (plist-get laravel--current-route-group :middleware))
         (group-name-prefix (or (plist-get laravel--current-route-group :name-prefix) ""))
         (group-kind (or (plist-get opts :group)
                         (plist-get laravel--current-route-group :group)
                         'web))
         (full-uri (laravel--join-uri prefix uri))
         (constraints (plist-get opts :where))
         (compiled (laravel--compile-uri full-uri constraints))
         (raw-name (plist-get opts :name))
         (full-name (when raw-name
                      (intern (concat group-name-prefix
                                      (if (symbolp raw-name) (symbol-name raw-name) raw-name)))))
         (mw (append group-mw (plist-get opts :middleware)))
         (route (laravel--make-route
                 :methods (if (listp methods) methods (list methods))
                 :uri full-uri
                 :group group-kind
                 :pattern (car compiled)
                 :param-names (cdr compiled)
                 :handler handler
                 :name full-name
                 :middleware mw
                 :constraints constraints)))
    (setf (laravel-router-routes router)
          (append (laravel-router-routes router) (list route)))
    (when full-name
      (puthash full-name route (laravel-router-named-routes router)))
    route))

(defun laravel-router-match (router method path)
  "Find matching route on ROUTER for METHOD and PATH.
Returns `(ROUTE . PARAMS-ALIST)' or nil."
  (let ((norm-path (laravel--normalize-uri path))
        (match-method (if (eq method 'HEAD) 'GET method)))
    (cl-loop for route in (laravel-router-routes router)
             when (and (memq match-method (laravel-route-methods route))
                       (string-match (laravel-route-pattern route) norm-path))
             return
             (let ((params nil)
                   (idx 1))
               (dolist (p (laravel-route-param-names route))
                 (push (cons p (match-string idx norm-path)) params)
                 (setq idx (1+ idx)))
               (cons route (nreverse params))))))

(defun laravel-route-url (name &optional params app)
  "Generate URL path for named route NAME substituting PARAMS (plist or alist)."
  (let* ((a (laravel-app app))
         (router (laravel-app-router a))
         (route (and router (gethash name (laravel-router-named-routes router)))))
    (unless route
      (signal 'laravel-error (list (format "Route `%s' is not defined" name))))
    (let* ((uri (laravel-route-uri route))
           (used-keys nil)
           (param-lookup
            (lambda (sym)
              (let ((s (symbol-name sym))
                    (kw (intern (concat ":" (symbol-name sym)))))
                (cond
                 ((null params) nil)
                 ((keywordp (car params)) (plist-get params kw))
                 ((consp (car params))
                  (cdr (or (assq sym params) (assoc s params))))
                 (t nil))))))
      (dolist (p (laravel-route-param-names route))
        (let ((val (funcall param-lookup p)))
          (when val
            (push p used-keys)
            (let ((val-str (cond
                            ((stringp val) val)
                            ((numberp val) (number-to-string val))
                            ((and (listp val) (plist-get val :id))
                             (format "%s" (plist-get val :id)))
                            (t (format "%s" val)))))
              (setq uri (replace-regexp-in-string
                         (format "{%s\\??}" (regexp-quote (symbol-name p)))
                         (url-hexify-string val-str)
                         uri t t))))))
      uri)))

(defun laravel-redirect-route (name &optional params status)
  "Return a redirect `laravel-response' to named route NAME with PARAMS."
  (laravel-redirect (laravel-route-url name params) status))

;;; Resource & DSL Helpers

(defun laravel--singularize-param (resource-uri)
  "Derive singular route param name from RESOURCE-URI like \"/posts\" -> \"post\"."
  (let* ((parts (split-string (laravel--normalize-uri resource-uri) "/" t))
         (last (or (car (last parts)) "item")))
    (cond
     ((string-suffix-p "ies" last) (concat (substring last 0 -3) "y"))
     ((string-suffix-p "ses" last) (substring last 0 -2))
     ((string-suffix-p "s" last) (substring last 0 -1))
     (t last))))

(defun laravel-register-resources (router uri prefix-sym &rest opts)
  "Register standard RESTful CRUD routes for URI using PREFIX-SYM-<action> handlers."
  (let* ((base (laravel--normalize-uri uri))
         (param (laravel--singularize-param base))
         (res-name (or (plist-get opts :name)
                       (replace-regexp-in-string
                        "/" "."
                        (replace-regexp-in-string "\\`/" "" base))))
         (only (plist-get opts :only))
         (except (plist-get opts :except))
         (mw (plist-get opts :middleware))
         (actions `((index   GET    ,base                       "index")
                    (create  GET    ,(concat base "/create")     "create")
                    (store   POST   ,base                       "store")
                    (show    GET    ,(format "%s/{%s}" base param) "show")
                    (edit    GET    ,(format "%s/{%s}/edit" base param) "edit")
                    (update  (PUT PATCH) ,(format "%s/{%s}" base param) "update")
                    (destroy DELETE ,(format "%s/{%s}" base param) "destroy"))))
    (dolist (spec actions)
      (cl-destructuring-bind (act methods path suffix) spec
        (when (and (or (null only) (memq act only))
                   (not (memq act except)))
          (let ((fn (intern (format "%s-%s" prefix-sym suffix))))
            (when (fboundp fn)
              (laravel-router-add router methods path fn
                                  :name (intern (format "%s.%s" res-name act))
                                  :middleware mw))))))))

(defun laravel--expand-route-form (router-sym form)
  "Expand a single DSL FORM inside `laravel-routes' targeting ROUTER-SYM."
  (pcase form
    (`(GET ,uri ,handler . ,opts)
     `(laravel-router-add ,router-sym 'GET ,uri ,handler ,@opts))
    (`(POST ,uri ,handler . ,opts)
     `(laravel-router-add ,router-sym 'POST ,uri ,handler ,@opts))
    (`(PUT ,uri ,handler . ,opts)
     `(laravel-router-add ,router-sym 'PUT ,uri ,handler ,@opts))
    (`(PATCH ,uri ,handler . ,opts)
     `(laravel-router-add ,router-sym 'PATCH ,uri ,handler ,@opts))
    (`(DELETE ,uri ,handler . ,opts)
     `(laravel-router-add ,router-sym 'DELETE ,uri ,handler ,@opts))
    (`(MATCH ,methods ,uri ,handler . ,opts)
     `(laravel-router-add ,router-sym ,methods ,uri ,handler ,@opts))
    (`(view ,uri ,view-name . ,opts)
     `(laravel-router-add ,router-sym 'GET ,uri
                          (lambda (_req) (laravel-view ,view-name))
                          ,@opts))
    (`(redirect ,from ,to . ,rest)
     (let ((status (or (car rest) 302)))
       `(laravel-router-add ,router-sym 'GET ,from
                            (lambda (_req) (laravel-redirect ,to ,status)))))
    (`(resources ,uri ,handler-prefix . ,opts)
     `(laravel-register-resources ,router-sym ,uri ,handler-prefix ,@opts))
    (`(fallback ,handler)
     `(setf (laravel-router-fallback ,router-sym) ,handler))
    (`(group ,group-opts . ,body)
     `(let ((laravel--current-route-group
             (list :prefix (laravel--join-uri
                            (plist-get laravel--current-route-group :prefix)
                            ,(plist-get group-opts :prefix))
                   :middleware (append
                                (plist-get laravel--current-route-group :middleware)
                                ,(plist-get group-opts :middleware))
                   :name-prefix (concat
                                 (or (plist-get laravel--current-route-group :name-prefix) "")
                                 (or ,(plist-get group-opts :name-prefix) ""))
                   :group (or ,(plist-get group-opts :group)
                              (plist-get laravel--current-route-group :group)))))
        ,@(mapcar (lambda (f) (laravel--expand-route-form router-sym f)) body)))
    (_ form)))

(defmacro laravel-routes (group-or-router &rest body)
  "Define routes in GROUP-OR-ROUTER using a declarative S-expression DSL.
GROUP-OR-ROUTER can be a group symbol like `:web', `:api', or a router expr."
  (declare (indent 1))
  (let ((router-sym (gensym "router-"))
        (group-sym (pcase group-or-router
                     (:web 'web)
                     (:api 'api)
                     (_ nil))))
    (if group-sym
        `(let* ((,router-sym (or (laravel-app-router (laravel-app))
                                 (setf (laravel-app-router (laravel-app))
                                       (laravel-make-router))))
                (laravel--current-route-group
                 (list :prefix ,(if (eq group-sym 'api) "/api" "")
                       :group ',group-sym)))
           ,@(mapcar (lambda (f) (laravel--expand-route-form router-sym f)) body)
           ,router-sym)
      `(let ((,router-sym ,group-or-router))
         ,@(mapcar (lambda (f) (laravel--expand-route-form router-sym f)) body)
         ,router-sym))))

(defun laravel-route-list (&optional app)
  "Return a list of plists describing every route registered on APP."
  (let* ((a (laravel-app app))
         (router (laravel-app-router a)))
    (when router
      (mapcar (lambda (r)
                (list :methods (mapconcat #'symbol-name (laravel-route-methods r) "|")
                      :uri (laravel-route-uri r)
                      :name (if (laravel-route-name r)
                                (symbol-name (laravel-route-name r))
                              "")
                      :group (symbol-name (laravel-route-group r))
                      :handler (format "%S" (laravel-route-handler r))))
              (laravel-router-routes router)))))

(provide 'laravel-routing)
;;; laravel-routing.el ends here
