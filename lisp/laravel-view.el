;;; laravel-view.el --- S-expression HTML DSL and file template views -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Friends of Emacs-PHP development
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Provides two complementary, Elisp-native ways to render HTML:
;; 1. `laravel-html' — a safe, auto-escaping S-expression HTML DSL.
;; 2. `laravel-view' — file-based templates under `resources/views/' with
;;    `{{ var }}', `{{{ raw }}}', `{% if %}', `{% for %}', and `{% extends %}'.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'laravel-core)
(require 'laravel-http)

;;; Auto-escaping S-expression HTML DSL

(defconst laravel--html-void-tags
  '(area base br col embed hr img input link meta param source track wbr)
  "HTML void elements that have no closing tag.")

(defun laravel-html-escape (val)
  "Convert VAL to an HTML-escaped string."
  (save-match-data
    (let ((s (cond
              ((null val) "")
              ((stringp val) val)
              (t (format "%s" val)))))
      (setq s (replace-regexp-in-string "&" "&amp;" s t t))
      (setq s (replace-regexp-in-string "<" "&lt;" s t t))
      (setq s (replace-regexp-in-string ">" "&gt;" s t t))
      (setq s (replace-regexp-in-string "\"" "&quot;" s t t))
      (setq s (replace-regexp-in-string "'" "&#39;" s t t))
      s)))

(defun laravel-html-raw (str)
  "Mark STR as trusted raw HTML that bypasses escaping."
  (cons :laravel-raw (or str "")))

(defun laravel-html-render-node (node)
  "Render S-expression HTML NODE into an HTML string."
  (cond
   ((null node) "")
   ((and (consp node) (eq (car node) :laravel-raw)) (cdr node))
   ((stringp node) (laravel-html-escape node))
   ((numberp node) (number-to-string node))
   ((and (listp node) (symbolp (car node)) (not (keywordp (car node))))
    (let* ((tag (car node))
           (rest (cdr node))
           (attrs nil)
           (children nil))
      (while (and rest (keywordp (car rest)))
        (let ((k (substring (symbol-name (car rest)) 1))
              (v (cadr rest)))
          (when v
            (if (eq v t)
                (push (format " %s" k) attrs)
              (push (format " %s=\"%s\"" k (laravel-html-escape v)) attrs))))
        (setq rest (cddr rest)))
      (setq children rest)
      (let ((attr-str (apply #'concat (nreverse attrs)))
            (tag-name (symbol-name tag)))
        (if (memq tag laravel--html-void-tags)
            (format "<%s%s>" tag-name attr-str)
          (format "<%s%s>%s</%s>"
                  tag-name
                  attr-str
                  (mapconcat #'laravel-html-render-node children "")
                  tag-name)))))
   ((listp node)
    (mapconcat #'laravel-html-render-node node ""))
   (t (laravel-html-escape node))))

(defun laravel--expand-sexp-html (form)
  "Compile S-expression HTML FORM into an expression returning safe HTML."
  (pcase form
    (`(raw ,expr) `(laravel-html-raw ,expr))
    (`(csrf) `(laravel-html-raw (laravel-csrf-field)))
    (`(method ,m) `(laravel-html-raw (laravel-method-field ,m)))
    (`(when ,cond . ,body)
     `(when ,cond (list ,@(mapcar #'laravel--expand-sexp-html body))))
    (`(unless ,cond . ,body)
     `(unless ,cond (list ,@(mapcar #'laravel--expand-sexp-html body))))
    (`(if ,cond ,then . ,else)
     `(if ,cond
          ,(laravel--expand-sexp-html then)
        ,(when else `(list ,@(mapcar #'laravel--expand-sexp-html else)))))
    (`(let ,bindings . ,body)
     `(let ,bindings (list ,@(mapcar #'laravel--expand-sexp-html body))))
    (`(let* ,bindings . ,body)
     `(let* ,bindings (list ,@(mapcar #'laravel--expand-sexp-html body))))
    (`(when-let* ,bindings . ,body)
     `(when-let* ,bindings (list ,@(mapcar #'laravel--expand-sexp-html body))))
    (`(,(or 'laravel-let-plist 'let-plist) ,bindings ,plist-expr . ,body)
     `(laravel-let-plist ,bindings ,plist-expr
        (list ,@(mapcar #'laravel--expand-sexp-html body))))
    (`(progn . ,body)
     `(list ,@(mapcar #'laravel--expand-sexp-html body)))
    (`(each (,var ,seq) . ,body)
     `(mapcar (lambda (,var)
                (list ,@(mapcar #'laravel--expand-sexp-html body)))
              ,seq))
    (`(,tag . ,rest)
     (if (and (symbolp tag) (not (fboundp tag)) (not (macrop tag)))
         (let ((compiled-args nil))
           (while (and rest (keywordp (car rest)))
             (push `',(car rest) compiled-args)
             (push (cadr rest) compiled-args)
             (setq rest (cddr rest)))
           (dolist (child rest)
             (push (laravel--expand-sexp-html child) compiled-args))
           `(list ',tag ,@(nreverse compiled-args)))
       form))
    (_ form)))

(defun laravel-csrf-field ()
  "Return a hidden HTML input containing the active CSRF token."
  (let ((tok (if (fboundp 'laravel-csrf-token) (laravel-csrf-token) "")))
    (format "<input type=\"hidden\" name=\"_token\" value=\"%s\">"
            (laravel-html-escape tok))))

(defun laravel-method-field (method)
  "Return a hidden HTML input spoofing HTTP METHOD (e.g. PUT or DELETE)."
  (format "<input type=\"hidden\" name=\"_method\" value=\"%s\">"
          (laravel-html-escape (upcase (format "%s" method)))))

(defmacro laravel-html (&rest forms)
  "Render S-expression HTML FORMS into an auto-escaped HTML string.
Supports tags like `(div :class \"box\" (h1 title))', `(raw html)',
`(when cond ...)', and `(each (item items) (li item))'."
  `(laravel-html-render-node
    (list ,@(mapcar #'laravel--expand-sexp-html forms))))

;;; File-based Template Views

(cl-defstruct (laravel-view
               (:constructor laravel--make-view)
               (:copier nil))
  "Represents a view to be rendered from `resources/views/'."
  (name nil)
  (data nil))

(defun laravel-view (name &rest data)
  "Create a `laravel-view' for template NAME with DATA plist or alist."
  (let ((d (if (and (= (length data) 1) (listp (car data)))
               (car data)
             data)))
    (laravel--make-view :name name :data d)))

(defun laravel--view-file-path (name &optional app)
  "Resolve template file path for view NAME (dot notation) in APP."
  (let* ((a (laravel-app app))
         (rel (concat (replace-regexp-in-string "\\." "/" name) ".html"))
         (paths (or (laravel-app-view-paths a)
                    (list (laravel-path "resources/views" a)))))
    (cl-loop for dir in paths
             for candidate = (expand-file-name rel dir)
             when (file-readable-p candidate)
             return candidate)))

(defun laravel-view-exists-p (name &optional app)
  "Return non-nil if view NAME exists in APP."
  (not (null (laravel--view-file-path name app))))

(defun laravel--template-lookup (expr data)
  "Resolve dotted template EXPR against DATA (plist/alist)."
  (let* ((parts (split-string (string-trim expr) "\\." t))
         (cur data))
    (dolist (p parts cur)
      (setq cur (laravel--lookup-plist-or-alist cur p)))))

(defun laravel--template-truthy-p (val)
  "Return non-nil if template value VAL is truthy."
  (not (or (null val) (eq val :json-false) (equal val "") (equal val 0))))

(defun laravel--render-template-string (tpl data &optional app)
  "Render template string TPL with DATA."
  (let ((out tpl)
        (blocks (make-hash-table :test 'equal)))
    ;; Handle {% extends "parent" %}
    (when (string-match "\\`[ \t\n]*{%[ \t]*extends[ \t]+\"\\([^\"]+\\)\"[ \t]*%}" out)
      (let ((parent-name (match-string 1 out))
            (rest (substring out (match-end 0))))
        (while (string-match "{%[ \t]*block[ \t]+\\([A-Za-z0-9_]+\\)[ \t]*%}\\(\\(?:.\\|\n\\)*?\\){%[ \t]*endblock[ \t]*%}" rest)
          (puthash (match-string 1 rest) (match-string 2 rest) blocks)
          (setq rest (substring rest (match-end 0))))
        (let ((parent-path (laravel--view-file-path parent-name app)))
          (unless parent-path
            (signal 'laravel-error (list (format "Parent view `%s' not found" parent-name))))
          (let ((parent-tpl (with-temp-buffer
                              (insert-file-contents parent-path)
                              (buffer-string))))
            (setq out (replace-regexp-in-string
                       "{%[ \t]*block[ \t]+\\([A-Za-z0-9_]+\\)[ \t]*%}\\(\\(?:.\\|\n\\)*?\\){%[ \t]*endblock[ \t]*%}"
                       (lambda (m)
                         (save-match-data
                           (let ((bname (match-string 1 m))
                                 (default-body (match-string 2 m)))
                             (or (gethash bname blocks) default-body))))
                       parent-tpl t t))))))
    ;; Handle {% for item in list %}...{% endfor %}
    (while (string-match "{%[ \t]*for[ \t]+\\([A-Za-z0-9_]+\\)[ \t]+in[ \t]+\\([A-Za-z0-9_.]+\\)[ \t]*%}\\(\\(?:.\\|\n\\)*?\\){%[ \t]*endfor[ \t]*%}" out)
      (let* ((m-start (match-beginning 0))
             (m-end (match-end 0))
             (var-name (match-string 1 out))
             (seq-expr (match-string 2 out))
             (body (match-string 3 out))
             (items (laravel--template-lookup seq-expr data))
             (rendered
              (if (listp items)
                  (mapconcat (lambda (item)
                               (let ((sub-data (append (list (intern (concat ":" var-name)) item)
                                                       data)))
                                 (laravel--render-template-string body sub-data app)))
                             items "")
                "")))
        (setq out (concat (substring out 0 m-start) rendered (substring out m-end)))))
    ;; Handle {% if cond %}...{% else %}...{% endif %}
    (while (string-match "{%[ \t]*if[ \t]+\\([A-Za-z0-9_.]+\\)[ \t]*%}\\(\\(?:.\\|\n\\)*?\\){%[ \t]*endif[ \t]*%}" out)
      (let* ((m-start (match-beginning 0))
             (m-end (match-end 0))
             (cond-expr (match-string 1 out))
             (inner (match-string 2 out))
             (parts (split-string inner "{%[ \t]*else[ \t]*%}"))
             (then-branch (car parts))
             (else-branch (or (cadr parts) ""))
             (val (laravel--template-lookup cond-expr data))
             (chosen (if (laravel--template-truthy-p val) then-branch else-branch))
             (rendered (laravel--render-template-string chosen data app)))
        (setq out (concat (substring out 0 m-start) rendered (substring out m-end)))))
    ;; Handle {{{ raw }}}
    (setq out (replace-regexp-in-string
               "{{{\\([^}]+\\)}}}"
               (lambda (m)
                 (save-match-data
                   (let ((v (laravel--template-lookup (match-string 1 m) data)))
                     (if (null v) "" (format "%s" v)))))
               out t t))
    ;; Handle {{ escaped }}
    (setq out (replace-regexp-in-string
               "{{\\([^}]+\\)}}"
               (lambda (m)
                 (save-match-data
                   (let ((v (laravel--template-lookup (match-string 1 m) data)))
                     (laravel-html-escape v))))
               out t t))
    out))

(defun laravel-view-render-string (view &optional app)
  "Render `laravel-view' VIEW into an HTML string."
  (let* ((a (laravel-app app))
         (name (laravel-view-name view))
         (path (laravel--view-file-path name a)))
    (unless path
      (signal 'laravel-error (list (format "View `%s' not found" name))))
    (let* ((tpl (with-temp-buffer
                  (insert-file-contents path)
                  (buffer-string)))
           (merged (append (laravel-view-data view)
                           (laravel-app-view-globals a))))
      (laravel--render-template-string tpl merged a))))

(add-to-list 'laravel-response-coercers
             (cons #'laravel-view-p
                   (lambda (v)
                     (laravel-response-html (laravel-view-render-string v)))))

(provide 'laravel-view)
;;; laravel-view.el ends here
