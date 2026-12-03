;;; app.el --- Bootstrap for 2ch-style BBS sample application -*- lexical-binding: t; -*-

;;; Code:

(defconst bbs-app-root-dir
  (file-name-directory
   (directory-file-name
    (file-name-directory (or load-file-name buffer-file-name))))
  "Root directory of the BBS sample application.")

(defconst bbs-framework-lisp-dir
  (expand-file-name "../../lisp" bbs-app-root-dir)
  "Path to the laravel-elisp framework `lisp/' directory.")

(add-to-list 'load-path bbs-framework-lisp-dir)

(require 'laravel)
(require 'bbs-migrations (expand-file-name "database/migrations/migrations.el" bbs-app-root-dir))
(require 'bbs-model-board (expand-file-name "models/board.el" bbs-app-root-dir))
(require 'bbs-model-thread (expand-file-name "models/thread.el" bbs-app-root-dir))
(require 'bbs-model-post (expand-file-name "models/bbs_post.el" bbs-app-root-dir))
(require 'bbs-actions (expand-file-name "actions/bbs_actions.el" bbs-app-root-dir))
(require 'bbs-seeders (expand-file-name "database/seeders/seeders.el" bbs-app-root-dir))
(require 'bbs-handler-boards (expand-file-name "handlers/boards.el" bbs-app-root-dir))
(require 'bbs-handler-threads (expand-file-name "handlers/threads.el" bbs-app-root-dir))
(require 'bbs-handler-posts (expand-file-name "handlers/bbs_posts.el" bbs-app-root-dir))
(require 'bbs-routes-web (expand-file-name "routes/web.el" bbs-app-root-dir))
(require 'bbs-routes-api (expand-file-name "routes/api.el" bbs-app-root-dir))

(defun bbs-app-configure (&rest extra-opts)
  "Configure and return a `laravel-app' for the 2ch-style BBS sample."
  (apply #'laravel-configure
         (append
          extra-opts
          (list
           :name "Elispちゃんねる"
           :base-path bbs-app-root-dir
           :db-database (or (getenv "DB_DATABASE") "storage/database/bbs.sqlite")
           :routes (list #'bbs-routes-web #'bbs-routes-api)
           :migrations #'bbs-migrations
           :seeders #'bbs-seeders))))

(defun bbs-app-create (&rest extra-opts)
  "Create and boot the BBS application."
  (let ((app (apply #'bbs-app-configure extra-opts)))
    (setq laravel-current-app app)
    (laravel-boot app)))

(provide 'bbs-bootstrap)
;;; app.el ends here
