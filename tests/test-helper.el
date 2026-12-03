;;; test-helper.el --- ERT test bootstrap for laravel-elisp -*- lexical-binding: t; -*-

;;; Code:

(let ((root (file-name-directory
             (directory-file-name
              (file-name-directory (or load-file-name buffer-file-name))))))
  (add-to-list 'load-path (expand-file-name "lisp" root))
  (load (expand-file-name "bootstrap/app.el" root) nil t))

(require 'laravel-test)

(setq laravel-test-app-factory
      (lambda ()
        (app-configure
         :env "testing"
         :debug t
         :db-database ":memory:"
         :env-overrides '(("APP_ENV" . "testing")
                          ("BCRYPT_ROUNDS" . "4")
                          ("CACHE_DRIVER" . "memory")
                          ("QUEUE_CONNECTION" . "sync")
                          ("SESSION_DRIVER" . "memory")))))

(provide 'test-helper)
;;; test-helper.el ends here
