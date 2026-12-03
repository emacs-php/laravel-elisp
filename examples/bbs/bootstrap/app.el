;;; app.el --- Bootstrap for 2ch-style BBS sample application -*- lexical-binding: t; -*-

;;; Code:

(add-to-list 'load-path
             (expand-file-name "../../../lisp"
                               (file-name-directory (or load-file-name buffer-file-name))))

(require 'laravel)

(laravel-defapp bbs
  :name "Elispちゃんねる"
  :db-database "storage/database/bbs.sqlite"
  :load ("database/migrations/migrations"
         "models/board"
         "models/thread"
         "models/bbs_post"
         "actions/bbs_actions"
         "database/seeders/seeders"
         "handlers/boards"
         "handlers/threads"
         "handlers/bbs_posts"
         "routes/web"
         "routes/api")
  :routes (list #'bbs-routes-web #'bbs-routes-api)
  :migrations #'bbs-migrations
  :seeders #'bbs-seeders)

;;; app.el ends here
