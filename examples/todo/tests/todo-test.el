;;; todo-test.el --- Feature tests for TODO sample application -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'url-util)

(let* ((this-dir (file-name-directory (or load-file-name buffer-file-name)))
       (app-dir (file-name-directory (directory-file-name this-dir)))
       (fw-lisp (expand-file-name "../../lisp" app-dir)))
  (add-to-list 'load-path fw-lisp)
  (load (expand-file-name "bootstrap/app.el" app-dir) nil t))

(require 'laravel-test)

(defun todo-test-app ()
  "Create an isolated in-memory TODO app for testing."
  (todo-app-configure :env "testing" :db-database ":memory:"))

(laravel-deftest todo-renders-seeded-tasks-and-filters (:app (todo-test-app) :seed t)
  (thread-first (laravel-test-get "/")
                (laravel-assert-ok)
                (laravel-assert-see "Design laravel-elisp architecture")
                (laravel-assert-see "2 active task(s) remaining"))
  (thread-first (laravel-test-get "/todos?filter=completed")
                (laravel-assert-ok)
                (laravel-assert-see "Design laravel-elisp architecture")
                (laravel-assert-dont-see "Write TODO sample"))
  (thread-first (laravel-test-get "/todos?q=2ch")
                (laravel-assert-ok)
                (laravel-assert-see "Explore 2ch-style thread-float BBS")
                (laravel-assert-dont-see "Design laravel-elisp")))

(laravel-deftest todo-html-form-lifecycle-with-csrf-validation-and-spoofing (:app (todo-test-app))
  ;; 1. Visit /todos to establish session and extract CSRF token
  (let* ((page (laravel-test-get "/todos"))
         (body (laravel-response-body page)))
    (laravel-assert-ok page)
    (should (string-match "name=\"_token\" value=\"\\([^\"]+\\)\"" body))
    (let ((tok (match-string 1 body)))
      ;; 2. Submit invalid empty title via HTML form -> 302 back + flashed error
      (let ((bad (laravel-test-post
                  "/todos"
                  (format "_token=%s&title=&priority=high" (url-hexify-string tok))
                  nil
                  '(("Content-Type" . "application/x-www-form-urlencoded")))))
        (laravel-assert-redirect bad "/"))
      ;; Re-render shows flashed validation error
      (thread-first (laravel-test-get "/todos")
                    (laravel-assert-ok)
                    (laravel-assert-see "The title field is required."))

      ;; 3. Submit valid task via HTML form
      (let ((ok (laravel-test-post
                 "/todos"
                 (format "_token=%s&title=%s&priority=high"
                         (url-hexify-string tok)
                         (url-hexify-string "Buy milk & <eggs>"))
                 nil
                 '(("Content-Type" . "application/x-www-form-urlencoded")))))
        (laravel-assert-redirect ok "/todos"))
      ;; Task appears HTML-escaped with flash message
      (thread-first (laravel-test-get "/todos")
                    (laravel-assert-ok)
                    (laravel-assert-see "Task added!")
                    (laravel-assert-see "Buy milk &amp; &lt;eggs&gt;"))

      ;; 4. Toggle completion using _method=PUT form spoofing
      (let* ((created (laravel-first (laravel-where (todo-query) 'title "Buy milk & <eggs>")))
             (id (plist-get created :id)))
        (should (= (plist-get created :completed) 0))
        (thread-first (laravel-test-post
                       (format "/todos/%d/complete" id)
                       (format "_token=%s&_method=PUT" (url-hexify-string tok))
                       nil
                       '(("Content-Type" . "application/x-www-form-urlencoded")))
                      (laravel-assert-redirect "/todos"))
        (let ((done-item (todo-find id)))
          (should (= (plist-get done-item :completed) 1))
          (should (plist-get done-item :completed_at)))

        ;; 5. Reopen using _method=DELETE
        (thread-first (laravel-test-post
                       (format "/todos/%d/complete" id)
                       (format "_token=%s&_method=DELETE" (url-hexify-string tok))
                       nil
                       '(("Content-Type" . "application/x-www-form-urlencoded")))
                      (laravel-assert-redirect "/todos"))
        (should (= (plist-get (todo-find id) :completed) 0))

        ;; 6. Delete task using _method=DELETE
        (thread-first (laravel-test-post
                       (format "/todos/%d" id)
                       (format "_token=%s&_method=DELETE" (url-hexify-string tok))
                       nil
                       '(("Content-Type" . "application/x-www-form-urlencoded")))
                      (laravel-assert-redirect "/todos"))
        (laravel-assert-database-missing 'todos (list :id id))))))

(laravel-deftest todo-json-api-crud (:app (todo-test-app))
  (thread-first (laravel-test-post-json "/api/todos"
                                        '(:title "API Task" :priority "low"))
                (laravel-assert-created)
                (laravel-assert-json-path "todo.title" "API Task")
                (laravel-assert-json-path "todo.priority" "low"))
  (thread-first (laravel-test-get-json "/api/todos")
                (laravel-assert-ok)
                (laravel-assert-json-path "active_count" 1)))

(provide 'todo-test)
;;; todo-test.el ends here
