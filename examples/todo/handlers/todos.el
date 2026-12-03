;;; todos.el --- Resource handler for TODO items -*- lexical-binding: t; -*-

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'laravel-core)
(require 'laravel-http)
(require 'laravel-middleware)
(require 'laravel-validation)
(require 'laravel-db)
(require 'laravel-model)
(require 'laravel-routing)
(require 'laravel-view)

(defconst todo--page-css
  "body{font-family:system-ui,-apple-system,sans-serif;max-width:720px;margin:2rem auto;padding:0 1rem;background:#f7f7f9;color:#222}
h1{margin-bottom:.25rem}
.card{background:#fff;border:1px solid #e2e2e8;border-radius:8px;padding:1rem 1.25rem;margin-bottom:1rem;box-shadow:0 1px 2px rgba(0,0,0,.04)}
.row{display:flex;gap:.5rem;align-items:center;flex-wrap:wrap}
input[type=text],select{padding:.5rem .6rem;border:1px solid #ccc;border-radius:6px;font-size:.95rem}
input[type=text]{flex:1;min-width:180px}
button{padding:.5rem .85rem;border:0;border-radius:6px;background:#2563eb;color:#fff;cursor:pointer;font-size:.9rem}
button.secondary{background:#64748b}
button.danger{background:#dc2626}
.flash{padding:.6rem .9rem;border-radius:6px;background:#dcfce7;color:#166534;margin-bottom:1rem}
.err{padding:.6rem .9rem;border-radius:6px;background:#fee2e2;color:#991b1b;margin-bottom:1rem}
.todo-item{display:flex;justify-content:space-between;align-items:center;padding:.65rem 0;border-bottom:1px solid #eee;gap:.75rem}
.todo-item:last-child{border-bottom:0}
.done-title{text-decoration:line-through;color:#888}
.badge{font-size:.75rem;padding:.15rem .45rem;border-radius:999px;background:#e2e8f0;color:#334155}
.badge-high{background:#fee2e2;color:#991b1b}
.badge-low{background:#e0f2fe;color:#075985}
.filters a{margin-right:.75rem;color:#2563eb;text-decoration:none}
.filters a.active{font-weight:700;text-decoration:underline}"
  "Embedded styles for the TODO HTML UI.")

(defun todo--render-item-row (item)
  "Render a single TODO ITEM row with toggle and delete forms."
  (let* ((id (plist-get item :id))
         (title (plist-get item :title))
         (notes (plist-get item :notes))
         (prio (or (plist-get item :priority) "medium"))
         (done-p (= (or (plist-get item :completed) 0) 1))
         (complete-url (format "/todos/%d/complete" id))
         (delete-url (format "/todos/%d" id)))
    (laravel-html
     (div :class "todo-item"
          (div
           (span :class (if done-p "done-title" "") title)
           " "
           (span :class (format "badge badge-%s" prio) prio)
           (when (and notes (not (string-empty-p notes)))
             (div :style "font-size:.85rem;color:#666" notes)))
          (div :class "row"
               (form :method "POST" :action complete-url :style "margin:0"
                     (csrf)
                     (method (if done-p "DELETE" "PUT"))
                     (button :type "submit" :class (if done-p "secondary" "")
                             (if done-p "Reopen" "Done")))
               (form :method "POST" :action delete-url :style "margin:0"
                     (csrf)
                     (method "DELETE")
                     (button :type "submit" :class "danger" "Delete")))))))

(defun todo--render-page (items filter query active-count)
  "Render the full TODO list HTML page using `laravel-html'."
  (let ((status (laravel-session-get-flash :status))
        (title-err (laravel-validation-error-for 'title))
        (old-title (laravel-old 'title "")))
    (laravel-html
     (raw "<!doctype html>")
     (html :lang "en"
           (head
            (meta :charset "utf-8")
            (meta :name "viewport" :content "width=device-width, initial-scale=1")
            (title "Laravel-Elisp TODO")
            (style (raw todo--page-css)))
           (body
            (h1 "Laravel-Elisp TODO")
            (p :style "color:#555;margin-top:0"
               (format "%d active task(s) remaining" active-count))
            (when status (div :class "flash" status))
            (when title-err (div :class "err" title-err))
            (div :class "card"
                 (form :method "POST" :action "/todos" :class "row"
                       (csrf)
                       (input :type "text" :name "title"
                              :placeholder "What needs to be done?"
                              :value old-title)
                       (select :name "priority"
                               (option :value "low" "Low")
                               (option :value "medium" :selected t "Medium")
                               (option :value "high" "High"))
                       (button :type "submit" "Add Task")))
            (div :class "card"
                 (div :class "row filters" :style "justify-content:space-between;margin-bottom:.75rem"
                      (div
                       (a :href "/todos?filter=all"
                          :class (if (string= filter "all") "active" "") "All")
                       (a :href "/todos?filter=active"
                          :class (if (string= filter "active") "active" "") "Active")
                       (a :href "/todos?filter=completed"
                          :class (if (string= filter "completed") "active" "") "Completed"))
                      (form :method "GET" :action "/todos" :class "row" :style "margin:0"
                            (input :type "hidden" :name "filter" :value filter)
                            (input :type "text" :name "q" :placeholder "Search..."
                                   :value (or query "") :style "min-width:120px")
                            (button :type "submit" :class "secondary" "Filter")))
                 (if (null items)
                     (p :style "color:#777" "No tasks match the current filter.")
                   (each (it items)
                     (raw (todo--render-item-row it))))))))))

(defun todo-todos-index (req)
  "List TODO items filtered by `?filter=all|active|completed' and `?q='."
  (let* ((filter (or (laravel-request-query-param "filter" nil req) "all"))
         (q (string-trim (or (laravel-request-query-param "q" "" req) "")))
         (qb (pcase filter
               ("active" (laravel-scope (todo-query) 'pending))
               ("completed" (laravel-scope (todo-query) 'done))
               (_ (todo-query)))))
    (unless (string-empty-p q)
      (setq qb (laravel-where qb 'title 'like (format "%%%s%%" q))))
    (let ((items (laravel-get (laravel-order-by (laravel-latest qb 'created_at) 'id 'desc)))
          (active-count (laravel-count (laravel-scope (todo-query) 'pending))))
      (if (laravel-request-wants-json-p req)
          (laravel-response-json (list :todos items :active_count active-count))
        (laravel-response-html (todo--render-page items filter q active-count))))))

(defun todo-todos-show (req)
  "Show a single TODO item as JSON."
  (let ((item (laravel-from-route 'todo 'todo req)))
    (laravel-response-json (list :todo item))))

(defun todo-todos-store (req)
  "Validate and store a new TODO item."
  (let* ((input (laravel-validate req
                  '((title :required :string (:max 255))
                    (notes :nullable :string (:max 1000))
                    (priority :nullable :string (:in "low" "medium" "high")))))
         (item (todo-create
                (list :title (string-trim (plist-get input :title))
                      :notes (plist-get input :notes)
                      :priority (or (plist-get input :priority) "medium")))))
    (if (laravel-request-wants-json-p req)
        (laravel-response-json (list :todo item) 201)
      (laravel-session-flash :status "Task added!" req)
      (laravel-redirect-route 'todos.index))))

(defun todo-todos-update (req)
  "Validate and update an existing TODO item."
  (let* ((item (laravel-from-route 'todo 'todo req))
         (input (laravel-validate req
                  '((title :required :string (:max 255))
                    (notes :nullable :string (:max 1000))
                    (priority :nullable :string (:in "low" "medium" "high"))
                    (completed :nullable :boolean))))
         (attrs (list :title (string-trim (plist-get input :title))
                      :notes (plist-get input :notes)
                      :priority (or (plist-get input :priority)
                                    (plist-get item :priority)))))
    (when (plist-member input :completed)
      (setq attrs (plist-put attrs :completed (if (plist-get input :completed) 1 0))))
    (let ((updated (todo-update item attrs)))
      (if (laravel-request-wants-json-p req)
          (laravel-response-json (list :todo updated))
        (laravel-session-flash :status "Task updated!" req)
        (laravel-redirect-route 'todos.index)))))

(defun todo-todos-destroy (req)
  "Delete a TODO item."
  (let ((item (laravel-from-route 'todo 'todo req)))
    (todo-delete item)
    (if (laravel-request-wants-json-p req)
        (laravel-make-response :status 204 :body "")
      (laravel-session-flash :status "Task deleted." req)
      (laravel-redirect-route 'todos.index))))

(provide 'todo-handler-todos)
;;; todos.el ends here
