;;; laravel-db.el --- SQLite database, query builder, schema, and migrations -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Friends of Emacs-PHP development
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Built on Emacs 29+ native `sqlite' support. Provides connection management,
;; parameterized query builder (`laravel-table'), schema blueprint DSL, and
;; batch-tracked database migrations.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'sqlite)
(require 'laravel-core)

;;; Identifier safety & value normalization

(defun laravel--quote-ident (name)
  "Validate and quote SQL identifier NAME (symbol or string)."
  (let ((s (cond
            ((keywordp name) (substring (symbol-name name) 1))
            ((symbolp name) (symbol-name name))
            (t name))))
    (setq s (replace-regexp-in-string "-" "_" s))
    (unless (string-match-p "\\`[A-Za-z_][A-Za-z0-9_.*]*\\'" s)
      (signal 'laravel-error (list (format "Unsafe SQL identifier: %S" name))))
    s))

(defun laravel--sql-param (val)
  "Normalize Elisp VAL for `sqlite-execute' / `sqlite-select' binding."
  (cond
   ((eq val t) 1)
   ((eq val :json-false) 0)
   ((null val) nil)
   ((symbolp val) (symbol-name val))
   (t val)))

(defun laravel--row-to-plist (cols row)
  "Convert SQLite column list COLS and ROW values into a keyword plist."
  (let (plist)
    (cl-loop for col in cols
             for val in row
             do (setq plist (plist-put plist (intern (concat ":" col)) val)))
    plist))

;;; Connection management

(defun laravel-db (&optional app)
  "Return the active SQLite connection handle for APP, opening it if needed."
  (let ((a (laravel-app app)))
    (or (laravel-app-db a)
        (let ((target (or (laravel-app-db-database a) ":memory:")))
          (unless (string= target ":memory:")
            (let ((abs (laravel-path target a)))
              (make-directory (file-name-directory abs) t)
              (setq target abs)))
          (let ((conn (if (string= target ":memory:")
                          (sqlite-open)
                        (sqlite-open target))))
            (sqlite-execute conn "PRAGMA foreign_keys = ON")
            (setf (laravel-app-db a) conn)
            conn)))))

(defun laravel-db-close (&optional app)
  "Close APP's SQLite database connection if open."
  (let ((a (laravel-app app)))
    (when (laravel-app-db a)
      (sqlite-close (laravel-app-db a))
      (setf (laravel-app-db a) nil))))

(defun laravel-db-select (sql &optional params app)
  "Execute parameterized SELECT SQL with PARAMS and return a list of plists."
  (let* ((conn (laravel-db app))
         (bound (mapcar #'laravel--sql-param params))
         (res (sqlite-select conn sql bound 'full))
         (cols (car res))
         (rows (cdr res)))
    (mapcar (lambda (row) (laravel--row-to-plist cols row)) rows)))

(defun laravel-db-execute (sql &optional params app)
  "Execute parameterized DML/DDL SQL with PARAMS and return affected row count."
  (let ((conn (laravel-db app))
        (bound (mapcar #'laravel--sql-param params)))
    (sqlite-execute conn sql bound)))

(defun laravel-db-insert-get-id (sql &optional params app)
  "Execute INSERT SQL with PARAMS and return `last_insert_rowid()'."
  (let ((conn (laravel-db app))
        (bound (mapcar #'laravel--sql-param params)))
    (sqlite-execute conn sql bound)
    (caar (sqlite-select conn "SELECT last_insert_rowid()"))))

(defun laravel-db-transaction (fn &optional app)
  "Execute FN inside a SQLite transaction on APP."
  (let ((conn (laravel-db app)))
    (sqlite-transaction conn)
    (condition-case err
        (prog1 (funcall fn)
          (sqlite-commit conn))
      (error
       (ignore-errors (sqlite-rollback conn))
       (signal (car err) (cdr err))))))

;;; Query Builder

(cl-defstruct (laravel-query-builder
               (:constructor laravel--make-qb)
               (:copier laravel--copy-qb))
  "Immutable-style SQL query builder."
  (table nil)
  (model nil)
  (columns '("*"))
  (distinct-p nil)
  (joins nil)
  (wheres nil)
  (groups nil)
  (havings nil)
  (orders nil)
  (limit-val nil)
  (offset-val nil)
  (eager-loads nil)
  (with-counts nil)
  (soft-delete-col nil)
  (trashed-mode 'exclude))

(defun laravel-table (table &optional model)
  "Start a query builder for TABLE (symbol or string), optionally bound to MODEL."
  (laravel--make-qb :table (laravel--quote-ident table) :model model))

(defun laravel-select (qb &rest cols)
  "Set selected columns COLS on QB."
  (let ((copy (laravel--copy-qb qb)))
    (setf (laravel-query-builder-columns copy)
          (mapcar #'laravel--quote-ident cols))
    copy))

(defun laravel-distinct (qb)
  "Mark query builder QB as SELECT DISTINCT."
  (let ((copy (laravel--copy-qb qb)))
    (setf (laravel-query-builder-distinct-p copy) t)
    copy))

(defun laravel-join (qb table left op-or-right &optional right join-type)
  "Add JOIN TABLE ON LEFT OP RIGHT to QB (default INNER JOIN)."
  (let* ((copy (laravel--copy-qb qb))
         (has-op (not (null right)))
         (op (if has-op (laravel--normalize-op op-or-right) "="))
         (rhs (if has-op right op-or-right))
         (jtype (or join-type "INNER JOIN"))
         (frag (format "%s %s ON %s %s %s"
                       jtype
                       (laravel--quote-ident table)
                       (laravel--quote-ident left)
                       op
                       (laravel--quote-ident rhs))))
    (setf (laravel-query-builder-joins copy)
          (append (laravel-query-builder-joins copy) (list frag)))
    copy))

(defun laravel-left-join (qb table left op-or-right &optional right)
  "Add LEFT JOIN TABLE ON LEFT OP RIGHT to QB."
  (if right
      (laravel-join qb table left op-or-right right "LEFT JOIN")
    (laravel-join qb table left '= op-or-right "LEFT JOIN")))

(defun laravel-group-by (qb &rest cols)
  "Add GROUP BY COLS to QB."
  (let ((copy (laravel--copy-qb qb)))
    (setf (laravel-query-builder-groups copy)
          (append (laravel-query-builder-groups copy)
                  (mapcar #'laravel--quote-ident cols)))
    copy))

(defun laravel-having (qb col op-or-val &optional val)
  "Add HAVING clause on COL to QB."
  (let* ((copy (laravel--copy-qb qb))
         (has-op (not (null val)))
         (op (if has-op (laravel--normalize-op op-or-val) "="))
         (v (if has-op val op-or-val)))
    (setf (laravel-query-builder-havings copy)
          (append (laravel-query-builder-havings copy)
                  (list (list :col (laravel--quote-ident col) :op op :val v))))
    copy))

(defun laravel--normalize-op (op)
  "Normalize comparison operator symbol/string OP."
  (pcase op
    ((or '= 'eq "=") "=")
    ((or '!= '<> 'neq "!=" "<>") "!=")
    ((or '< 'lt "<") "<")
    ((or '<= 'lte "<=") "<=")
    ((or '> 'gt ">") ">")
    ((or '>= 'gte ">=") ">=")
    ((or 'like "like" "LIKE") "LIKE")
    (_ (signal 'laravel-error (list (format "Unsupported SQL operator: %S" op))))))

(defun laravel-where (qb col op-or-val &optional val)
  "Add AND WHERE clause for COL on QB.
Supports 3-arg (=) and 4-arg `(laravel-where qb col op val)' forms."
  (let* ((copy (laravel--copy-qb qb))
         (has-op (not (null val)))
         (op (if has-op (laravel--normalize-op op-or-val) "="))
         (v (if has-op val op-or-val))
         (clause (list :bool 'AND :type 'basic :col (laravel--quote-ident col) :op op :val v)))
    (setf (laravel-query-builder-wheres copy)
          (append (laravel-query-builder-wheres copy) (list clause)))
    copy))

(defun laravel-or-where (qb col op-or-val &optional val)
  "Add OR WHERE clause for COL on QB."
  (let* ((copy (laravel--copy-qb qb))
         (has-op (not (null val)))
         (op (if has-op (laravel--normalize-op op-or-val) "="))
         (v (if has-op val op-or-val))
         (clause (list :bool 'OR :type 'basic :col (laravel--quote-ident col) :op op :val v)))
    (setf (laravel-query-builder-wheres copy)
          (append (laravel-query-builder-wheres copy) (list clause)))
    copy))

(defun laravel-where-null (qb col)
  "Add WHERE COL IS NULL to QB."
  (let ((copy (laravel--copy-qb qb)))
    (setf (laravel-query-builder-wheres copy)
          (append (laravel-query-builder-wheres copy)
                  (list (list :bool 'AND :type 'null :col (laravel--quote-ident col)))))
    copy))

(defun laravel-where-not-null (qb col)
  "Add WHERE COL IS NOT NULL to QB."
  (let ((copy (laravel--copy-qb qb)))
    (setf (laravel-query-builder-wheres copy)
          (append (laravel-query-builder-wheres copy)
                  (list (list :bool 'AND :type 'not-null :col (laravel--quote-ident col)))))
    copy))

(defun laravel-where-in (qb col values)
  "Add WHERE COL IN (VALUES...) to QB."
  (let ((copy (laravel--copy-qb qb)))
    (setf (laravel-query-builder-wheres copy)
          (append (laravel-query-builder-wheres copy)
                  (list (list :bool 'AND :type 'in :col (laravel--quote-ident col) :vals values))))
    copy))

(defun laravel-order-by (qb col &optional dir)
  "Add ORDER BY COL DIR (`asc' or `desc') to QB."
  (let* ((copy (laravel--copy-qb qb))
         (d (if (and dir (member (downcase (format "%s" dir)) '("desc" "DESC")))
                "DESC"
              "ASC")))
    (setf (laravel-query-builder-orders copy)
          (append (laravel-query-builder-orders copy)
                  (list (format "%s %s" (laravel--quote-ident col) d))))
    copy))

(defun laravel-latest (qb &optional col)
  "Order QB descending by COL (default `created_at')."
  (laravel-order-by qb (or col 'created_at) 'desc))

(defun laravel-oldest (qb &optional col)
  "Order QB ascending by COL (default `created_at')."
  (laravel-order-by qb (or col 'created_at) 'asc))

(defun laravel-limit (qb n)
  "Limit QB to N rows."
  (let ((copy (laravel--copy-qb qb)))
    (setf (laravel-query-builder-limit-val copy) n)
    copy))

(defun laravel-offset (qb n)
  "Offset QB by N rows."
  (let ((copy (laravel--copy-qb qb)))
    (setf (laravel-query-builder-offset-val copy) n)
    copy))

(defun laravel--compile-wheres (wheres)
  "Compile WHERES into `(SQL-FRAGMENT . PARAMS-LIST)'."
  (if (null wheres)
      (cons "" nil)
    (let ((parts nil)
          (params nil)
          (first t))
      (dolist (w wheres)
        (let* ((bool (if first "" (format " %s " (plist-get w :bool))))
               (type (plist-get w :type))
               (col (plist-get w :col)))
          (setq first nil)
          (pcase type
            ('basic
             (push (format "%s%s %s ?" bool col (plist-get w :op)) parts)
             (push (plist-get w :val) params))
            ('null
             (push (format "%s%s IS NULL" bool col) parts))
            ('not-null
             (push (format "%s%s IS NOT NULL" bool col) parts))
            ('in
             (let ((vals (plist-get w :vals)))
               (if (null vals)
                   (push (format "%s1 = 0" bool) parts)
                 (push (format "%s%s IN (%s)"
                               bool col
                               (mapconcat (lambda (_) "?") vals ", "))
                       parts)
                 (dolist (v vals) (push v params))))))))
      (cons (concat " WHERE " (string-join (nreverse parts) ""))
            (nreverse params)))))

(defun laravel--effective-wheres (qb)
  "Return QB wheres including soft-delete constraint if configured."
  (let ((wheres (laravel-query-builder-wheres qb))
        (sd-col (laravel-query-builder-soft-delete-col qb))
        (mode (laravel-query-builder-trashed-mode qb)))
    (if (null sd-col)
        wheres
      (pcase mode
        ('exclude (append wheres (list (list :bool 'AND :type 'null :col sd-col))))
        ('only (append wheres (list (list :bool 'AND :type 'not-null :col sd-col))))
        (_ wheres)))))

(defun laravel--compile-havings (havings)
  "Compile HAVINGS list into `(SQL-FRAGMENT . PARAMS-LIST)'."
  (if (null havings)
      (cons "" nil)
    (let ((parts nil)
          (params nil))
      (dolist (h havings)
        (push (format "%s %s ?" (plist-get h :col) (plist-get h :op)) parts)
        (push (plist-get h :val) params))
      (cons (concat " HAVING " (string-join (nreverse parts) " AND "))
            (nreverse params)))))

(defun laravel--compile-select (qb)
  "Compile QB into `(SQL . PARAMS)'."
  (let* ((cols (string-join (laravel-query-builder-columns qb) ", "))
         (joins (laravel-query-builder-joins qb))
         (where-pair (laravel--compile-wheres (laravel--effective-wheres qb)))
         (groups (laravel-query-builder-groups qb))
         (having-pair (laravel--compile-havings (laravel-query-builder-havings qb)))
         (orders (laravel-query-builder-orders qb))
         (lim (laravel-query-builder-limit-val qb))
         (off (laravel-query-builder-offset-val qb))
         (sql (concat (format "SELECT %s%s FROM %s"
                              (if (laravel-query-builder-distinct-p qb) "DISTINCT " "")
                              cols
                              (laravel-query-builder-table qb))
                      (when joins (concat " " (string-join joins " ")))
                      (car where-pair)
                      (when groups (concat " GROUP BY " (string-join groups ", ")))
                      (car having-pair)
                      (when orders (concat " ORDER BY " (string-join orders ", ")))
                      (when lim (format " LIMIT %d" lim))
                      (when off (format " OFFSET %d" off)))))
    (cons sql (append (cdr where-pair) (cdr having-pair)))))

(defvar laravel-post-query-hook nil
  "Function `(fn qb rows)' called after `laravel-get' to hydrate models/relations.")

(defun laravel-get (qb)
  "Execute SELECT on QB and return rows (hydrating models if configured)."
  (let* ((compiled (laravel--compile-select qb))
         (rows (laravel-db-select (car compiled) (cdr compiled))))
    (if (and (laravel-query-builder-model qb) laravel-post-query-hook)
        (funcall laravel-post-query-hook qb rows)
      rows)))

(defun laravel-first (qb)
  "Execute QB with LIMIT 1 and return the first row or nil."
  (car (laravel-get (laravel-limit qb 1))))

(defun laravel-first-or-fail (qb)
  "Execute QB with LIMIT 1 or signal `laravel-not-found-error' if none."
  (or (laravel-first qb)
      (laravel-abort 404 "Record not found")))

(defun laravel-count (qb)
  "Return the number of matching rows for QB."
  (or (laravel--run-aggregate qb "COUNT" "*") 0))

(defun laravel--run-aggregate (qb fn-name col)
  "Run SQL aggregate FN-NAME (`COUNT', `SUM', `AVG', `MIN', `MAX') on COL for QB."
  (let* ((c (if (equal col "*") "*" (laravel--quote-ident col)))
         (joins (laravel-query-builder-joins qb))
         (where-pair (laravel--compile-wheres (laravel--effective-wheres qb)))
         (sql (concat (format "SELECT %s(%s) AS aggregate FROM %s"
                              fn-name c (laravel-query-builder-table qb))
                      (when joins (concat " " (string-join joins " ")))
                      (car where-pair)))
         (row (car (laravel-db-select sql (cdr where-pair)))))
    (plist-get row :aggregate)))

(defun laravel-sum (qb col)
  "Return numeric SUM of COL for rows matching QB (0 if empty)."
  (or (laravel--run-aggregate qb "SUM" col) 0))

(defun laravel-avg (qb col)
  "Return numeric AVG of COL for rows matching QB, or nil if empty."
  (laravel--run-aggregate qb "AVG" col))

(defun laravel-min (qb col)
  "Return MIN value of COL for rows matching QB, or nil."
  (laravel--run-aggregate qb "MIN" col))

(defun laravel-max (qb col)
  "Return MAX value of COL for rows matching QB, or nil."
  (laravel--run-aggregate qb "MAX" col))

(defun laravel-pluck (qb col &optional key-col)
  "Return a list of COL values from QB (or `(KEY . VAL)' alist with KEY-COL)."
  (let* ((val-kw (intern (concat ":" (laravel--quote-ident col))))
         (key-kw (and key-col (intern (concat ":" (laravel--quote-ident key-col)))))
         (rows (laravel-get qb)))
    (if key-kw
        (mapcar (lambda (r) (cons (plist-get r key-kw) (plist-get r val-kw))) rows)
      (mapcar (lambda (r) (plist-get r val-kw)) rows))))

(defun laravel-chunk (qb size fn)
  "Process QB rows in batches of SIZE by invoking FN `(fn batch)'.
Stops early when FN returns `:stop'."
  (let ((page 1)
        (keep-going t))
    (while keep-going
      (let ((batch (laravel-get (laravel-offset (laravel-limit qb size)
                                                (* (1- page) size)))))
        (if (null batch)
            (setq keep-going nil)
          (when (eq (funcall fn batch) :stop)
            (setq keep-going nil))
          (when (< (length batch) size)
            (setq keep-going nil))
          (setq page (1+ page)))))))

(defun laravel-exists-p (qb)
  "Return non-nil if any row matches QB."
  (> (laravel-count qb) 0))

(defun laravel-paginate (qb &optional per-page page)
  "Paginate QB returning a plist of `:data', `:total', and page metadata."
  (let* ((pp (max 1 (or per-page 15)))
         (pg (max 1 (or page 1)))
         (total (laravel-count qb))
         (last-page (max 1 (ceiling (/ (float total) pp))))
         (data (laravel-get (laravel-offset (laravel-limit qb pp) (* (1- pg) pp)))))
    (list :data data
          :total total
          :per_page pp
          :current_page pg
          :last_page last-page)))

(defun laravel-cursor-paginate (qb &optional per-page cursor cursor-col direction)
  "Cursor-paginate QB by CURSOR-COL (default `id') in DIRECTION (`asc'/`desc').
Returns plist `(:data ROWS :per_page PP :has_more BOOL :next_cursor VAL)'."
  (let* ((pp (max 1 (or per-page 15)))
         (col (or cursor-col 'id))
         (desc-p (and direction (member (downcase (format "%s" direction)) '("desc" "DESC"))))
         (op (if desc-p '< '>))
         (dir (if desc-p 'desc 'asc))
         (col-kw (intern (concat ":" (laravel--quote-ident col))))
         (q (if cursor (laravel-where qb col op cursor) qb))
         (ordered (laravel-order-by q col dir))
         (fetched (laravel-get (laravel-limit ordered (1+ pp))))
         (has-more (> (length fetched) pp))
         (data (if has-more (cl-subseq fetched 0 pp) fetched))
         (next-cur (and has-more data (plist-get (car (last data)) col-kw))))
    (list :data data
          :per_page pp
          :has_more has-more
          :next_cursor next-cur)))

(defun laravel-insert (qb values-plist)
  "Insert VALUES-PLIST into QB's table and return the new row ID."
  (let ((cols nil)
        (placeholders nil)
        (params nil)
        (cur values-plist))
    (while cur
      (push (laravel--quote-ident (car cur)) cols)
      (push "?" placeholders)
      (push (cadr cur) params)
      (setq cur (cddr cur)))
    (let ((sql (format "INSERT INTO %s (%s) VALUES (%s)"
                       (laravel-query-builder-table qb)
                       (string-join (nreverse cols) ", ")
                       (string-join (nreverse placeholders) ", "))))
      (laravel-db-insert-get-id sql (nreverse params)))))

(defun laravel-update (qb values-plist)
  "Update rows matching QB with VALUES-PLIST and return affected row count."
  (let ((sets nil)
        (params nil)
        (cur values-plist))
    (while cur
      (push (format "%s = ?" (laravel--quote-ident (car cur))) sets)
      (push (cadr cur) params)
      (setq cur (cddr cur)))
    (let* ((where-pair (laravel--compile-wheres (laravel--effective-wheres qb)))
           (sql (concat (format "UPDATE %s SET %s"
                                (laravel-query-builder-table qb)
                                (string-join (nreverse sets) ", "))
                        (car where-pair))))
      (laravel-db-execute sql (append (nreverse params) (cdr where-pair))))))

(defun laravel-delete (qb)
  "Delete rows matching QB and return affected row count."
  (let* ((where-pair (laravel--compile-wheres (laravel--effective-wheres qb)))
         (sql (concat (format "DELETE FROM %s" (laravel-query-builder-table qb))
                      (car where-pair))))
    (laravel-db-execute sql (cdr where-pair))))

(defun laravel-increment (qb col &optional amount)
  "Atomically increment COL by AMOUNT (default 1) on rows matching QB."
  (let* ((c (laravel--quote-ident col))
         (delta (or amount 1))
         (where-pair (laravel--compile-wheres (laravel--effective-wheres qb)))
         (sql (concat (format "UPDATE %s SET %s = COALESCE(%s, 0) + ?"
                              (laravel-query-builder-table qb) c c)
                      (car where-pair))))
    (laravel-db-execute sql (cons delta (cdr where-pair)))))

;;; Schema Builder

(cl-defstruct (laravel-blueprint
               (:constructor laravel--make-blueprint)
               (:copier nil))
  "Table schema blueprint used inside `laravel-schema-create'."
  (table nil)
  (columns nil))

(defun laravel--bp-add-column (bp name sql-type &rest opts)
  "Append column definition for NAME of SQL-TYPE with OPTS to BP."
  (let* ((col (laravel--quote-ident name))
         (nullable (plist-get opts :nullable))
         (unique (plist-get opts :unique))
         (pk (plist-get opts :primary-key))
         (refs (plist-get opts :references))
         (cascade (plist-get opts :cascade-on-delete))
         (default-val (plist-get opts :default))
         (has-default (plist-member opts :default))
         (parts (list col sql-type)))
    (when pk (setq parts (append parts '("PRIMARY KEY AUTOINCREMENT"))))
    (when (and (not pk) (not nullable))
      (setq parts (append parts '("NOT NULL"))))
    (when unique (setq parts (append parts '("UNIQUE"))))
    (when has-default
      (setq parts (append parts (list (format "DEFAULT %s"
                                              (cond
                                               ((null default-val) "NULL")
                                               ((numberp default-val) (number-to-string default-val))
                                               ((eq default-val t) "1")
                                               ((eq default-val :json-false) "0")
                                               (t (format "'%s'"
                                                          (replace-regexp-in-string "'" "''" (format "%s" default-val))))))))))
    (when refs
      (let ((ref-tbl (laravel--quote-ident (if (consp refs) (car refs) refs)))
            (ref-col (laravel--quote-ident (or (and (consp refs) (cadr refs)) 'id))))
        (setq parts (append parts (list (format "REFERENCES %s(%s)" ref-tbl ref-col))))
        (when cascade
          (setq parts (append parts '("ON DELETE CASCADE"))))))
    (setf (laravel-blueprint-columns bp)
          (append (laravel-blueprint-columns bp) (list (string-join parts " "))))
    bp))

(defun laravel-bp-id (bp &optional col)
  "Add auto-incrementing primary key COL (default `id') to BP."
  (laravel--bp-add-column bp (or col 'id) "INTEGER" :primary-key t))

(defun laravel-bp-string (bp col &rest opts)
  "Add TEXT/VARCHAR column COL with OPTS to BP."
  (apply #'laravel--bp-add-column bp col "TEXT" opts))

(defun laravel-bp-text (bp col &rest opts)
  "Add TEXT column COL with OPTS to BP."
  (apply #'laravel--bp-add-column bp col "TEXT" opts))

(defun laravel-bp-integer (bp col &rest opts)
  "Add INTEGER column COL with OPTS to BP."
  (apply #'laravel--bp-add-column bp col "INTEGER" opts))

(defun laravel-bp-boolean (bp col &rest opts)
  "Add boolean (INTEGER 0/1) column COL with OPTS to BP."
  (apply #'laravel--bp-add-column bp col "INTEGER" opts))

(defun laravel-bp-timestamp (bp col &rest opts)
  "Add timestamp (TEXT ISO/SQL) column COL with OPTS to BP."
  (apply #'laravel--bp-add-column bp col "TEXT" opts))

(defun laravel-bp-timestamps (bp)
  "Add nullable `created_at' and `updated_at' columns to BP."
  (laravel-bp-timestamp bp 'created_at :nullable t)
  (laravel-bp-timestamp bp 'updated_at :nullable t))

(defun laravel-bp-remember-token (bp)
  "Add nullable `remember_token' column to BP."
  (laravel-bp-string bp 'remember_token :nullable t))

(defun laravel-bp-foreign-id (bp col &rest opts)
  "Add foreign ID INTEGER column COL with OPTS to BP."
  (apply #'laravel--bp-add-column bp col "INTEGER" opts))

(defun laravel-bp-soft-deletes (bp &optional col)
  "Add nullable `deleted_at' (or COL) timestamp column to BP."
  (laravel-bp-timestamp bp (or col 'deleted_at) :nullable t))

(defun laravel-schema-create (table fn)
  "Create TABLE by invoking FN with a `laravel-blueprint'."
  (let* ((tbl (laravel--quote-ident table))
         (bp (laravel--make-blueprint :table tbl)))
    (funcall fn bp)
    (let ((sql (format "CREATE TABLE IF NOT EXISTS %s (%s)"
                       tbl
                       (string-join (laravel-blueprint-columns bp) ", "))))
      (laravel-db-execute sql))))

(defun laravel-schema-table (table fn)
  "Alter existing TABLE by adding columns defined by FN on a blueprint."
  (let* ((tbl (laravel--quote-ident table))
         (bp (laravel--make-blueprint :table tbl)))
    (funcall fn bp)
    (dolist (col-def (laravel-blueprint-columns bp))
      (laravel-db-execute (format "ALTER TABLE %s ADD COLUMN %s" tbl col-def)))))

(defun laravel-schema-drop-if-exists (table)
  "Drop TABLE if it exists."
  (laravel-db-execute (format "DROP TABLE IF EXISTS %s" (laravel--quote-ident table))))

(defun laravel-schema-has-table-p (table)
  "Return non-nil if TABLE exists in the SQLite database."
  (not (null (laravel-db-select
              "SELECT name FROM sqlite_master WHERE type = 'table' AND name = ?"
              (list (laravel--quote-ident table))))))

;;; SQLite FTS5 Full-Text Search (Scout-style)

(defun laravel-schema-create-fts (fts-table columns)
  "Create an SQLite FTS5 virtual table FTS-TABLE indexing COLUMNS."
  (let ((tbl (laravel--quote-ident fts-table))
        (cols (mapcar #'laravel--quote-ident columns)))
    (laravel-db-execute
     (format "CREATE VIRTUAL TABLE IF NOT EXISTS %s USING fts5(record_id UNINDEXED, %s)"
             tbl (string-join cols ", ")))))

(defun laravel-fts-upsert (fts-table record-id fields-plist)
  "Index or update RECORD-ID in FTS-TABLE with FIELDS-PLIST."
  (let ((tbl (laravel--quote-ident fts-table))
        (cols (list "record_id"))
        (vals (list record-id))
        (cur fields-plist))
    (while cur
      (push (laravel--quote-ident (car cur)) cols)
      (push (format "%s" (or (cadr cur) "")) vals)
      (setq cur (cddr cur)))
    (laravel-db-execute (format "DELETE FROM %s WHERE record_id = ?" tbl)
                        (list record-id))
    (laravel-db-execute
     (format "INSERT INTO %s (%s) VALUES (%s)"
             tbl
             (string-join (nreverse cols) ", ")
             (mapconcat (lambda (_) "?") vals ", "))
     (nreverse vals))))

(defun laravel-fts-delete (fts-table record-id)
  "Remove RECORD-ID from FTS5 virtual table FTS-TABLE."
  (laravel-db-execute
   (format "DELETE FROM %s WHERE record_id = ?" (laravel--quote-ident fts-table))
   (list record-id)))

(defun laravel-fts-search (fts-table query &optional limit)
  "Search FTS-TABLE for QUERY ordered by BM25 relevance, returning ID plists."
  (if (or (null query) (string-empty-p (string-trim query)))
      nil
    (let ((tbl (laravel--quote-ident fts-table))
          (lim (or limit 50)))
      (laravel-db-select
       (format "SELECT record_id, bm25(%s) AS score FROM %s WHERE %s MATCH ? ORDER BY bm25(%s) ASC LIMIT %d"
               tbl tbl tbl tbl lim)
       (list query)))))

;;; Migrations

(defun laravel--ensure-migrations-table ()
  "Create the internal `migrations' tracking table if missing."
  (unless (laravel-schema-has-table-p 'migrations)
    (laravel-schema-create 'migrations
      (lambda (table)
        (laravel-bp-id table)
        (laravel-bp-string table 'migration)
        (laravel-bp-integer table 'batch)))))

(defun laravel-migration-entry (name up-fn &optional down-fn)
  "Construct a migration plist with NAME, UP-FN, and optional DOWN-FN."
  (list :name name :up up-fn :down down-fn))

(defun laravel--quote-bp-opts (opts)
  "Quote bare symbol/list `:references' target inside blueprint OPTS."
  (let ((res nil)
        (cur opts))
    (while cur
      (let ((k (car cur))
            (v (cadr cur)))
        (push k res)
        (if (and (eq k :references)
                 (or (and (symbolp v) (not (keywordp v)) (not (booleanp v)))
                     (and (consp v) (not (eq (car v) 'quote)))))
            (push `',v res)
          (push v res)))
      (setq cur (cddr cur)))
    (nreverse res)))

(defun laravel--expand-blueprint-col (bp-sym form)
  "Expand declarative column spec FORM against blueprint symbol BP-SYM."
  (pcase form
    (`(id) `(laravel-bp-id ,bp-sym))
    (`(id ,col) `(laravel-bp-id ,bp-sym ',col))
    (`(timestamps) `(laravel-bp-timestamps ,bp-sym))
    (`(remember-token) `(laravel-bp-remember-token ,bp-sym))
    (`(soft-deletes) `(laravel-bp-soft-deletes ,bp-sym))
    (`(soft-deletes ,col) `(laravel-bp-soft-deletes ,bp-sym ',col))
    (`(,(and kind (or 'string 'text 'integer 'boolean 'timestamp 'foreign-id))
       ,col . ,opts)
     `(,(intern (format "laravel-bp-%s" kind))
       ,bp-sym ',col ,@(laravel--quote-bp-opts opts)))
    (_ form)))

(defmacro laravel-create-table (table &rest columns)
  "Create TABLE using declarative S-expression COLUMNS specs."
  (declare (indent 1))
  (let ((bp-sym (gensym "table-")))
    `(laravel-schema-create ',table
       (lambda (,bp-sym)
         ,@(mapcar (lambda (c) (laravel--expand-blueprint-col bp-sym c))
                   columns)))))

(defmacro laravel-alter-table (table &rest columns)
  "Alter TABLE by adding declarative S-expression COLUMNS specs."
  (declare (indent 1))
  (let ((bp-sym (gensym "table-")))
    `(laravel-schema-table ',table
       (lambda (,bp-sym)
         ,@(mapcar (lambda (c) (laravel--expand-blueprint-col bp-sym c))
                   columns)))))

(defun laravel--expand-migration-step (step)
  "Expand migration STEP `(NAME . OPS)' into a `laravel-migration-entry' form."
  (let ((name (car step))
        (ops (cdr step)))
    (if (keywordp (car ops))
        (let ((up-form (plist-get ops :up))
              (down-form (plist-get ops :down)))
          `(laravel-migration-entry
            ,name
            (lambda () ,up-form)
            ,(when down-form `(lambda () ,down-form))))
      (let ((up-forms nil)
            (down-forms nil))
        (dolist (op ops)
          (pcase op
            (`(,(or 'create-table 'create) ,tbl . ,cols)
             (push `(laravel-create-table ,tbl ,@cols) up-forms)
             (push `(laravel-schema-drop-if-exists ',tbl) down-forms))
            (`(,(or 'alter-table 'alter) ,tbl . ,cols)
             (push `(laravel-alter-table ,tbl ,@cols) up-forms))
            (`(,(or 'drop-table 'drop) ,tbl)
             (push `(laravel-schema-drop-if-exists ',tbl) up-forms))
            (`(create-fts ,tbl . ,cols)
             (push `(laravel-schema-create-fts ',tbl ',cols) up-forms)
             (push `(laravel-schema-drop-if-exists ',tbl) down-forms))
            (`(session-table)
             (push '(laravel-session-create-table) up-forms)
             (push '(laravel-schema-drop-if-exists 'sessions) down-forms))
            (`(personal-access-tokens-table)
             (push '(laravel-personal-access-tokens-create-table) up-forms)
             (push '(laravel-schema-drop-if-exists 'personal_access_tokens) down-forms))
            (`(password-reset-tokens-table)
             (push '(laravel-password-reset-tokens-create-table) up-forms)
             (push '(laravel-schema-drop-if-exists 'password_reset_tokens) down-forms))
            (`(notifications-table)
             (push '(laravel-notifications-create-table) up-forms)
             (push '(laravel-schema-drop-if-exists 'notifications) down-forms))
            (`(jobs-table)
             (push '(laravel-jobs-create-table) up-forms)
             (push '(laravel-schema-drop-if-exists 'jobs) down-forms))
            (`(failed-jobs-table)
             (push '(laravel-failed-jobs-create-table) up-forms)
             (push '(laravel-schema-drop-if-exists 'failed_jobs) down-forms))
            (_
             (push op up-forms))))
        `(laravel-migration-entry
          ,name
          (lambda () ,@(nreverse up-forms))
          ,(when down-forms `(lambda () ,@down-forms)))))))

(defmacro laravel-defmigrations (fn-name &rest steps)
  "Define function FN-NAME returning declarative reversible migration STEPS."
  (declare (indent 1))
  `(defun ,fn-name ()
     ,(format "Return ordered migrations defined by `%s'." fn-name)
     (list ,@(mapcar #'laravel--expand-migration-step steps))))

(defun laravel-migrate (&optional app)
  "Run all pending migrations registered on APP. Returns list of executed names."
  (laravel-with-app (laravel-app app)
    (laravel--ensure-migrations-table)
    (let* ((applied (mapcar (lambda (r) (plist-get r :migration))
                            (laravel-db-select "SELECT migration FROM migrations")))
           (max-batch (or (plist-get (car (laravel-db-select
                                           "SELECT COALESCE(MAX(batch), 0) AS b FROM migrations"))
                                     :b)
                          0))
           (next-batch (1+ max-batch))
           (ran nil))
      (dolist (m (laravel-app-migrations (laravel-app)))
        (let ((name (plist-get m :name))
              (up (plist-get m :up)))
          (unless (member name applied)
            (laravel-db-transaction
             (lambda ()
               (funcall up)
               (laravel-db-execute
                "INSERT INTO migrations (migration, batch) VALUES (?, ?)"
                (list name next-batch))))
            (push name ran))))
      (nreverse ran))))

(defun laravel-migrate-rollback (&optional app)
  "Rollback the last migration batch on APP. Returns list of rolled back names."
  (laravel-with-app (laravel-app app)
    (laravel--ensure-migrations-table)
    (let* ((max-batch (or (plist-get (car (laravel-db-select
                                           "SELECT COALESCE(MAX(batch), 0) AS b FROM migrations"))
                                     :b)
                          0))
           (rows (when (> max-batch 0)
                   (laravel-db-select
                    "SELECT migration FROM migrations WHERE batch = ? ORDER BY id DESC"
                    (list max-batch))))
           (migs (laravel-app-migrations (laravel-app)))
           (rolled nil))
      (dolist (row rows)
        (let* ((name (plist-get row :migration))
               (entry (cl-find-if (lambda (m) (string= (plist-get m :name) name)) migs))
               (down (and entry (plist-get entry :down))))
          (laravel-db-transaction
           (lambda ()
             (when down (funcall down))
             (laravel-db-execute "DELETE FROM migrations WHERE migration = ?" (list name))))
          (push name rolled)))
      (nreverse rolled))))

(defun laravel-migrate-fresh (&optional app)
  "Drop all tables and re-run all migrations on APP."
  (laravel-with-app (laravel-app app)
    (let ((tables (laravel-db-select
                   "SELECT name FROM sqlite_master WHERE type = 'table' AND name NOT LIKE 'sqlite_%'")))
      (laravel-db-execute "PRAGMA foreign_keys = OFF")
      (unwind-protect
          (dolist (tbl tables)
            (laravel-schema-drop-if-exists (plist-get tbl :name)))
        (laravel-db-execute "PRAGMA foreign_keys = ON")))
    (laravel-migrate)))

(provide 'laravel-db)
;;; laravel-db.el ends here
