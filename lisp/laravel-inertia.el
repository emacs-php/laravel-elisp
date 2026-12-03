;;; laravel-inertia.el --- Inertia.js protocol support for SPA frontends -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Friends of Emacs-PHP development
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Implements Inertia.js server protocol: shared props, validation error
;; flashing, `X-Inertia' JSON responses, and root HTML shell rendering.

;;; Code:

(require 'cl-lib)
(require 'laravel-core)
(require 'laravel-http)
(require 'laravel-middleware)
(require 'laravel-model)
(require 'laravel-view)

(cl-defstruct (laravel-inertia-page
               (:constructor laravel--make-inertia-page)
               (:copier nil))
  "Represents an Inertia page response."
  (component nil)
  (props nil))

(defun laravel-inertia-render (component &rest props)
  "Return an Inertia response rendering COMPONENT with PROPS plist."
  (let ((p (if (and (= (length props) 1) (listp (car props)))
               (car props)
             props)))
    (laravel--make-inertia-page :component component :props p)))

(defun laravel--merge-plists (base extra)
  "Merge plist EXTRA onto plist BASE, returning a new plist."
  (let ((out (copy-sequence base))
        (cur extra))
    (while cur
      (setq out (plist-put out (car cur) (cadr cur)))
      (setq cur (cddr cur)))
    out))

(defun laravel--serialize-props (props)
  "Strip internal/hidden model attributes recursively from PROPS."
  (let ((out nil)
        (cur props))
    (while cur
      (let* ((k (car cur))
             (v (cadr cur))
             (clean-v (cond
                       ((and (listp v) (plist-get v :_model))
                        (laravel-model-serialize v))
                       ((and (listp v) (consp v) (listp (car v))
                             (plist-get (car v) :_model))
                        (laravel-model-serialize v))
                       (t v))))
        (setq out (plist-put out k clean-v)))
      (setq cur (cddr cur)))
    out))

(defun laravel--build-inertia-response (page &optional req)
  "Convert `laravel-inertia-page' PAGE into a JSON or HTML `laravel-response'."
  (let* ((app (laravel-app))
         (r (or req laravel-current-request))
         (share-fn (laravel-app-inertia-share app))
         (shared (if share-fn (funcall share-fn r) nil))
         (flash-errors (and r (laravel-session-get-flash :errors nil r)))
         (base-props (if flash-errors
                         (laravel--merge-plists shared (list :errors flash-errors))
                       shared))
         (all-props (laravel--serialize-props
                     (laravel--merge-plists base-props (laravel-inertia-page-props page))))
         (url (if r (laravel-request-path r) "/"))
         (version (or (laravel-app-inertia-version app) "1"))
         (page-obj (list :component (laravel-inertia-page-component page)
                         :props all-props
                         :url url
                         :version version)))
    (if (and r (laravel-request-inertia-p r))
        (laravel-response-json
         page-obj
         200
         '(("X-Inertia" . "true")
           ("Vary" . "X-Inertia")))
      (let* ((json-str (laravel-json-encode page-obj))
             (root-view (or (laravel-app-inertia-root-view app) "app")))
        (if (laravel-view-exists-p root-view app)
            (laravel-response-html
             (laravel-view-render-string
              (laravel-view root-view
                            :page_json json-str
                            :app_name (laravel-app-name app))
              app))
          (laravel-response-html
           (laravel-html
            (html
             (head (title (laravel-app-name app)))
             (body (div :id "app" :data-page json-str))))))))))

(defun laravel-inertia-middleware (req next)
  "Inertia middleware setting Vary header and handling Inertia errors."
  (let ((res (funcall next req)))
    (when (laravel-request-inertia-p req)
      (laravel-response-with-header res "Vary" "X-Inertia"))
    res))

(add-to-list 'laravel-response-coercers
             (cons #'laravel-inertia-page-p
                   (lambda (p) (laravel--build-inertia-response p))))

(provide 'laravel-inertia)
;;; laravel-inertia.el ends here
