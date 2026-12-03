;;; laravel-model.el --- Eloquent-style models, relationships, and factories -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Friends of Emacs-PHP development
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Provides `laravel-defmodel' for declaring models with table/column
;; conventions, timestamps, hidden serialization fields, eager-loaded
;; relationships (`has-many', `belongs-to', `has-one'), route model binding,
;; and `laravel-deffactory' / `laravel-factory' for test data generation.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'laravel-core)
(require 'laravel-http)
(require 'laravel-db)

(cl-defstruct (laravel-model-meta
               (:constructor laravel--make-model-meta)
               (:copier nil))
  "Metadata descriptor for a model declared with `laravel-defmodel'."
  (name nil)
  (table nil)
  (primary-key 'id)
  (route-key 'id)
  (timestamps t)
  (soft-deletes nil)
  (hidden nil)
  (fillable nil)
  (casts nil)
  (relations nil)
  (scopes nil)
  (hooks nil)
  (searchable nil))

(defvar laravel--registered-models (make-hash-table :test 'eq)
  "Global registry of `laravel-model-meta' definitions.")

(defvar laravel--registered-factories (make-hash-table :test 'eq)
  "Global registry of factory definitions.")

(defun laravel--get-model-meta (model-sym)
  "Look up `laravel-model-meta' for MODEL-SYM on current app or global registry."
  (or (and laravel-current-app
           (gethash model-sym (laravel-app-models laravel-current-app)))
      (gethash model-sym laravel--registered-models)
      (signal 'laravel-error (list (format "Unknown Laravel model: %S" model-sym)))))

(defun laravel--kw-for-col (col)
  "Convert column symbol COL to snake_case keyword (e.g. `user-id' -> `:user_id')."
  (intern (concat ":" (laravel--quote-ident col))))

(defun laravel--normalize-attrs (attrs)
  "Normalize ATTRS plist keys from kebab-case to snake_case keywords."
  (let (out
        (cur attrs))
    (while cur
      (let* ((k (car cur))
             (v (cadr cur))
             (nk (laravel--kw-for-col k)))
        (setq out (plist-put out nk v)))
      (setq cur (cddr cur)))
    out))

(defun laravel--strip-internal (record)
  "Return a clean plist copy of RECORD without `:_model' or hidden attributes."
  (let* ((model-sym (plist-get record :_model))
         (meta (and model-sym (ignore-errors (laravel--get-model-meta model-sym))))
         (hidden-kws (and meta (mapcar #'laravel--kw-for-col (laravel-model-meta-hidden meta))))
         (out nil)
         (cur record))
    (while cur
      (let ((k (car cur))
            (v (cadr cur)))
        (unless (or (eq k :_model) (memq k hidden-kws))
          (setq out (plist-put out k (laravel-model-serialize v)))))
      (setq cur (cddr cur)))
    out))

(defun laravel-model-serialize (record-or-list)
  "Serialize model RECORD-OR-LIST stripping hidden and internal keys."
  (cond
   ((null record-or-list) nil)
   ((and (consp record-or-list) (not (proper-list-p record-or-list)))
    (cons (car record-or-list) (laravel-model-serialize (cdr record-or-list))))
   ((and (listp record-or-list) (keywordp (car record-or-list)))
    (laravel--strip-internal record-or-list))
   ((proper-list-p record-or-list)
    (mapcar #'laravel-model-serialize record-or-list))
   (t record-or-list)))

(defmacro laravel-defmodel (name &rest opts)
  "Declare an Eloquent-style model NAME with keyword OPTS.
Options: `:table', `:primary-key', `:route-key', `:timestamps',
`:soft-deletes', `:hidden', `:fillable', `:relations', `:scopes',
`:hooks', `:searchable'."
  (declare (indent 1))
  (let* ((table (or (plist-get opts :table)
                    (laravel-pluralize (laravel-symbol-to-snake name))))
         (pk (or (plist-get opts :primary-key) 'id))
         (rk (or (plist-get opts :route-key) pk))
         (ts (if (plist-member opts :timestamps) (plist-get opts :timestamps) t))
         (sd (plist-get opts :soft-deletes))
         (hidden (plist-get opts :hidden))
         (fillable (plist-get opts :fillable))
         (relations (plist-get opts :relations))
         (scopes (plist-get opts :scopes))
         (hooks (plist-get opts :hooks))
         (searchable (plist-get opts :searchable))
         (s (symbol-name name)))
    `(progn
       (puthash ',name
                (laravel--make-model-meta
                 :name ',name
                 :table ,table
                 :primary-key ',pk
                 :route-key ',rk
                 :timestamps ,ts
                 :soft-deletes ,sd
                 :hidden ,hidden
                 :fillable ,fillable
                 :relations ,relations
                 :scopes ,scopes
                 :hooks ,hooks
                 :searchable ,searchable)
                laravel--registered-models)
       (defun ,(intern (format "%s-query" s)) ()
         ,(format "Start a query builder for `%s' records." s)
         (laravel-model-query ',name))
       (defun ,(intern (format "%s-find" s)) (id)
         ,(format "Find `%s' by primary key ID, or nil." s)
         (laravel-model-find ',name id))
       (defun ,(intern (format "%s-find-or-fail" s)) (id)
         ,(format "Find `%s' by primary key ID, or abort 404." s)
         (laravel-model-find-or-fail ',name id))
       (defun ,(intern (format "%s-all" s)) ()
         ,(format "Return all `%s' records." s)
         (laravel-model-all ',name))
       (defun ,(intern (format "%s-create" s)) (attrs)
         ,(format "Create a new `%s' record from ATTRS plist." s)
         (laravel-model-create ',name attrs))
       (defun ,(intern (format "%s-update" s)) (record attrs)
         ,(format "Update `%s' RECORD with ATTRS plist." s)
         (laravel-model-update ',name record attrs))
       (defun ,(intern (format "%s-delete" s)) (record-or-id)
         ,(format "Delete `%s' RECORD-OR-ID." s)
         (laravel-model-delete ',name record-or-id))
       (defun ,(intern (format "%s-save" s)) (record)
         ,(format "Persist changes on `%s' RECORD." s)
         (laravel-model-save ',name record))
       (defun ,(intern (format "%s-search" s)) (query &optional limit)
         ,(format "Full-text search `%s' records matching QUERY via FTS5." s)
         (laravel-model-search ',name query limit))
       ',name)))

;;; Model CRUD & Querying

(defun laravel--run-model-hook (meta hook-kw payload)
  "Run HOOK-KW from META's `:hooks' plist with PAYLOAD and return result."
  (let ((fn (plist-get (laravel-model-meta-hooks meta) hook-kw)))
    (if fn (funcall fn payload) payload)))

(defun laravel-model-query (model-sym)
  "Create a query builder bound to MODEL-SYM."
  (let* ((meta (laravel--get-model-meta model-sym))
         (qb (laravel-table (laravel-model-meta-table meta) model-sym)))
    (when (laravel-model-meta-soft-deletes meta)
      (setf (laravel-query-builder-soft-delete-col qb) "deleted_at"))
    qb))

(defun laravel-with-trashed (qb)
  "Include soft-deleted records in query builder QB."
  (let ((copy (laravel--copy-qb qb)))
    (setf (laravel-query-builder-trashed-mode copy) 'with)
    copy))

(defun laravel-only-trashed (qb)
  "Restrict query builder QB to only soft-deleted records."
  (let ((copy (laravel--copy-qb qb)))
    (setf (laravel-query-builder-trashed-mode copy) 'only)
    copy))

(defun laravel-scope (qb scope-name &rest args)
  "Apply named scope SCOPE-NAME with ARGS to model query builder QB."
  (let* ((model-sym (laravel-query-builder-model qb))
         (meta (laravel--get-model-meta model-sym))
         (scopes (laravel-model-meta-scopes meta))
         (pair (or (assq scope-name scopes)
                   (signal 'laravel-error
                           (list (format "Scope `%s' not defined on `%s'"
                                         scope-name model-sym))))))
    (apply (cdr pair) qb args)))

(defun laravel-model-find (model-sym id)
  "Find MODEL-SYM record by primary key ID."
  (let ((meta (laravel--get-model-meta model-sym)))
    (laravel-first
     (laravel-where (laravel-model-query model-sym)
                    (laravel-model-meta-primary-key meta)
                    id))))

(defun laravel-model-find-or-fail (model-sym id)
  "Find MODEL-SYM record by primary key ID or signal 404."
  (or (laravel-model-find model-sym id)
      (laravel-abort 404 (format "%s not found" model-sym))))

(defun laravel-model-all (model-sym)
  "Return all records for MODEL-SYM."
  (laravel-get (laravel-model-query model-sym)))

(defun laravel--model-fts-table (meta)
  "Return FTS5 virtual table name for model META."
  (concat (laravel-model-meta-table meta) "_fts"))

(defun laravel--sync-model-fts (meta record)
  "Sync searchable columns of RECORD into model META's FTS5 index if present."
  (let ((cols (laravel-model-meta-searchable meta)))
    (when (and cols record)
      (let ((fts-tbl (laravel--model-fts-table meta)))
        (when (laravel-schema-has-table-p fts-tbl)
          (let* ((pk-kw (laravel--kw-for-col (laravel-model-meta-primary-key meta)))
                 (rid (plist-get record pk-kw))
                 (fields nil))
            (dolist (c cols)
              (let ((kw (laravel--kw-for-col c)))
                (setq fields (plist-put fields kw (or (plist-get record kw) "")))))
            (laravel-fts-upsert fts-tbl rid fields)))))))

(defun laravel--remove-model-fts (meta id)
  "Remove primary key ID from model META's FTS5 index if present."
  (when (and id (laravel-model-meta-searchable meta))
    (let ((fts-tbl (laravel--model-fts-table meta)))
      (when (laravel-schema-has-table-p fts-tbl)
        (laravel-fts-delete fts-tbl id)))))

(defun laravel-model-search (model-sym query &optional limit)
  "Search MODEL-SYM via FTS5 virtual table and return hydrated rows by BM25 rank."
  (let* ((meta (laravel--get-model-meta model-sym))
         (fts-tbl (laravel--model-fts-table meta))
         (hits (laravel-fts-search fts-tbl query limit))
         (ids (mapcar (lambda (h) (plist-get h :record_id)) hits)))
    (if (null ids)
        nil
      (let* ((pk (laravel-model-meta-primary-key meta))
             (pk-kw (laravel--kw-for-col pk))
             (rows (laravel-get (laravel-where-in (laravel-model-query model-sym) pk ids)))
             (by-id (make-hash-table :test 'equal)))
        (dolist (r rows)
          (puthash (plist-get r pk-kw) r by-id))
        (delq nil (mapcar (lambda (id) (gethash id by-id)) ids))))))

(defun laravel-model-create (model-sym attrs)
  "Insert a new MODEL-SYM record from ATTRS plist and return it."
  (let* ((meta (laravel--get-model-meta model-sym))
         (data (laravel--run-model-hook
                meta :creating (laravel--normalize-attrs attrs)))
         (now (laravel-now-sql)))
    (when (laravel-model-meta-timestamps meta)
      (unless (plist-member data :created_at)
        (setq data (plist-put data :created_at now)))
      (unless (plist-member data :updated_at)
        (setq data (plist-put data :updated_at now))))
    (let* ((id (laravel-insert (laravel-model-query model-sym) data))
           (created (laravel-model-find model-sym id)))
      (laravel--sync-model-fts meta created)
      (laravel--run-model-hook meta :created created)
      created)))

(defun laravel-model-update (model-sym record attrs)
  "Update RECORD (or ID) of MODEL-SYM with ATTRS plist and return it."
  (let* ((meta (laravel--get-model-meta model-sym))
         (pk (laravel-model-meta-primary-key meta))
         (pk-kw (laravel--kw-for-col pk))
         (id (if (listp record) (plist-get record pk-kw) record))
         (data (laravel--run-model-hook
                meta :updating (laravel--normalize-attrs attrs))))
    (when (laravel-model-meta-timestamps meta)
      (unless (plist-member data :updated_at)
        (setq data (plist-put data :updated_at (laravel-now-sql)))))
    (laravel-update (laravel-where (laravel-model-query model-sym) pk id) data)
    (let ((updated (laravel-model-find model-sym id)))
      (laravel--sync-model-fts meta updated)
      (laravel--run-model-hook meta :updated updated)
      updated)))

(defun laravel-model-save (model-sym record)
  "Persist RECORD of MODEL-SYM (updating if primary key exists, else inserting)."
  (let* ((meta (laravel--get-model-meta model-sym))
         (pk (laravel-model-meta-primary-key meta))
         (pk-kw (laravel--kw-for-col pk))
         (id (plist-get record pk-kw))
         (clean (laravel--strip-internal record)))
    (if id
        (laravel-model-update model-sym id clean)
      (laravel-model-create model-sym clean))))

(defun laravel-model-delete (model-sym record-or-id)
  "Delete RECORD-OR-ID of MODEL-SYM (soft-deleting if enabled)."
  (let* ((meta (laravel--get-model-meta model-sym))
         (pk (laravel-model-meta-primary-key meta))
         (pk-kw (laravel--kw-for-col pk))
         (id (if (listp record-or-id) (plist-get record-or-id pk-kw) record-or-id))
         (target (if (listp record-or-id) record-or-id (laravel-model-find model-sym id)))
         (qb (laravel-where (laravel-model-query model-sym) pk id)))
    (when target (laravel--run-model-hook meta :deleting target))
    (prog1 (if (laravel-model-meta-soft-deletes meta)
               (laravel-update qb (list :deleted_at (laravel-now-sql)))
             (laravel-delete qb))
      (laravel--remove-model-fts meta id)
      (when target (laravel--run-model-hook meta :deleted target)))))

(defun laravel-model-restore (model-sym record-or-id)
  "Restore a soft-deleted RECORD-OR-ID of MODEL-SYM."
  (let* ((meta (laravel--get-model-meta model-sym))
         (pk (laravel-model-meta-primary-key meta))
         (pk-kw (laravel--kw-for-col pk))
         (id (if (listp record-or-id) (plist-get record-or-id pk-kw) record-or-id)))
    (laravel-update
     (laravel-with-trashed (laravel-where (laravel-model-query model-sym) pk id))
     (list :deleted_at nil))
    (laravel-model-find model-sym id)))

(defun laravel-model-force-delete (model-sym record-or-id)
  "Permanently delete RECORD-OR-ID of MODEL-SYM bypassing soft deletes."
  (let* ((meta (laravel--get-model-meta model-sym))
         (pk (laravel-model-meta-primary-key meta))
         (pk-kw (laravel--kw-for-col pk))
         (id (if (listp record-or-id) (plist-get record-or-id pk-kw) record-or-id)))
    (laravel-delete
     (laravel-with-trashed (laravel-where (laravel-model-query model-sym) pk id)))))

(defun laravel-model-first-or-create (model-sym search-attrs &optional extra-attrs)
  "Find first MODEL-SYM matching SEARCH-ATTRS, or create with merged EXTRA-ATTRS."
  (let ((qb (laravel-model-query model-sym))
        (norm-search (laravel--normalize-attrs search-attrs)))
    (let ((cur norm-search))
      (while cur
        (setq qb (laravel-where qb (car cur) (cadr cur)))
        (setq cur (cddr cur))))
    (or (laravel-first qb)
        (let ((merged (copy-sequence norm-search))
              (cur (laravel--normalize-attrs extra-attrs)))
          (while cur
            (setq merged (plist-put merged (car cur) (cadr cur)))
            (setq cur (cddr cur)))
          (laravel-model-create model-sym merged)))))

(defun laravel-model-update-or-create (model-sym search-attrs values-attrs)
  "Find MODEL-SYM matching SEARCH-ATTRS and update with VALUES-ATTRS, or create."
  (let ((qb (laravel-model-query model-sym))
        (norm-search (laravel--normalize-attrs search-attrs)))
    (let ((cur norm-search))
      (while cur
        (setq qb (laravel-where qb (car cur) (cadr cur)))
        (setq cur (cddr cur))))
    (let ((existing (laravel-first qb)))
      (if existing
          (laravel-model-update model-sym existing values-attrs)
        (let ((merged (copy-sequence norm-search))
              (cur (laravel--normalize-attrs values-attrs)))
          (while cur
            (setq merged (plist-put merged (car cur) (cadr cur)))
            (setq cur (cddr cur)))
          (laravel-model-create model-sym merged))))))

(defun laravel-from-route (model-sym &optional param-name req)
  "Resolve MODEL-SYM by route parameter PARAM-NAME (default MODEL-SYM)."
  (let* ((meta (laravel--get-model-meta model-sym))
         (pname (or param-name model-sym))
         (raw-val (laravel-request-param pname req))
         (rkey (laravel-model-meta-route-key meta)))
    (unless raw-val
      (laravel-abort 404 (format "Missing route parameter %s" pname)))
    (let ((val (if (and (eq rkey 'id) (string-match-p "\\`[0-9]+\\'" raw-val))
                   (string-to-number raw-val)
                 raw-val)))
      (laravel-first-or-fail
       (laravel-where (laravel-model-query model-sym) rkey val)))))

;;; Relationships & Eager Loading

(defun laravel-with (qb &rest relations)
  "Eager load RELATIONS on query builder QB."
  (let ((copy (laravel--copy-qb qb)))
    (setf (laravel-query-builder-eager-loads copy)
          (append (laravel-query-builder-eager-loads copy) relations))
    copy))

(defun laravel-with-count (qb &rest relations)
  "Attach `<relation>_count' counts for RELATIONS on QB."
  (let ((copy (laravel--copy-qb qb)))
    (setf (laravel-query-builder-with-counts copy)
          (append (laravel-query-builder-with-counts copy) relations))
    copy))

(defun laravel--find-relation-spec (model-sym rel-name)
  "Find relation spec for REL-NAME on MODEL-SYM."
  (let* ((meta (laravel--get-model-meta model-sym))
         (rel (cl-find-if (lambda (r) (eq (cadr r) rel-name))
                          (laravel-model-meta-relations meta))))
    (unless rel
      (signal 'laravel-error
              (list (format "Relation `%s' is not defined on model `%s'" rel-name model-sym))))
    rel))

(defun laravel--eager-load-into (model-sym rows rel-name)
  "Eager load REL-NAME onto ROWS of MODEL-SYM in one batched query."
  (if (null rows)
      rows
    (let* ((spec (laravel--find-relation-spec model-sym rel-name))
           (kind (car spec))
           (opts (cddr spec))
           (target-model (or (plist-get opts :model) rel-name))
           (rel-kw (laravel--kw-for-col rel-name)))
      (pcase kind
        ('belongs-to
         (let* ((fk (or (plist-get opts :foreign-key)
                        (intern (format "%s_id" rel-name))))
                (owner-key (or (plist-get opts :owner-key) 'id))
                (fk-kw (laravel--kw-for-col fk))
                (ok-kw (laravel--kw-for-col owner-key))
                (ids (delete-dups (delq nil (mapcar (lambda (r) (plist-get r fk-kw)) rows))))
                (related (when ids
                           (laravel-get (laravel-where-in (laravel-model-query target-model)
                                                          owner-key ids))))
                (by-id (make-hash-table :test 'equal)))
           (dolist (rel-row related)
             (puthash (plist-get rel-row ok-kw) rel-row by-id))
           (mapcar (lambda (r)
                     (plist-put (copy-sequence r) rel-kw
                                (gethash (plist-get r fk-kw) by-id)))
                   rows)))
        ('has-many
         (let* ((fk (or (plist-get opts :foreign-key)
                        (intern (format "%s_id" model-sym))))
                (local-key (or (plist-get opts :local-key) 'id))
                (fk-kw (laravel--kw-for-col fk))
                (lk-kw (laravel--kw-for-col local-key))
                (ids (delete-dups (delq nil (mapcar (lambda (r) (plist-get r lk-kw)) rows))))
                (related (when ids
                           (laravel-get (laravel-where-in (laravel-model-query target-model)
                                                          fk ids))))
                (grouped (make-hash-table :test 'equal)))
           (dolist (rel-row related)
             (let ((key (plist-get rel-row fk-kw)))
               (puthash key (append (gethash key grouped) (list rel-row)) grouped)))
           (mapcar (lambda (r)
                     (plist-put (copy-sequence r) rel-kw
                                (gethash (plist-get r lk-kw) grouped)))
                   rows)))
        ('has-one
         (let* ((fk (or (plist-get opts :foreign-key)
                        (intern (format "%s_id" model-sym))))
                (local-key (or (plist-get opts :local-key) 'id))
                (fk-kw (laravel--kw-for-col fk))
                (lk-kw (laravel--kw-for-col local-key))
                (ids (delete-dups (delq nil (mapcar (lambda (r) (plist-get r lk-kw)) rows))))
                (related (when ids
                           (laravel-get (laravel-where-in (laravel-model-query target-model)
                                                          fk ids))))
                (by-id (make-hash-table :test 'equal)))
           (dolist (rel-row related)
             (unless (gethash (plist-get rel-row fk-kw) by-id)
               (puthash (plist-get rel-row fk-kw) rel-row by-id)))
           (mapcar (lambda (r)
                     (plist-put (copy-sequence r) rel-kw
                                (gethash (plist-get r lk-kw) by-id)))
                   rows)))
        ('belongs-to-many
         (cl-destructuring-bind (pivot-tbl fk rk local-key rel-pk target-mod)
             (laravel--resolve-btm-meta model-sym rel-name opts)
           (let* ((lk-kw (laravel--kw-for-col local-key))
                  (fk-kw (laravel--kw-for-col fk))
                  (rk-kw (laravel--kw-for-col rk))
                  (rpk-kw (laravel--kw-for-col rel-pk))
                  (ids (delete-dups (delq nil (mapcar (lambda (r) (plist-get r lk-kw)) rows))))
                  (pivots (when ids
                            (laravel-get (laravel-where-in (laravel-table pivot-tbl) fk ids))))
                  (rel-ids (delete-dups (delq nil (mapcar (lambda (p) (plist-get p rk-kw)) pivots))))
                  (related (when rel-ids
                             (laravel-get (laravel-where-in (laravel-model-query target-mod)
                                                            rel-pk rel-ids))))
                  (by-rel-id (make-hash-table :test 'equal))
                  (grouped (make-hash-table :test 'equal)))
             (dolist (rel-row related)
               (puthash (plist-get rel-row rpk-kw) rel-row by-rel-id))
             (dolist (p pivots)
               (let ((owner-id (plist-get p fk-kw))
                     (item (gethash (plist-get p rk-kw) by-rel-id)))
                 (when item
                   (puthash owner-id (append (gethash owner-id grouped) (list item)) grouped))))
             (mapcar (lambda (r)
                       (plist-put (copy-sequence r) rel-kw
                                  (gethash (plist-get r lk-kw) grouped)))
                     rows))))
        (_ rows)))))

(defun laravel--resolve-btm-meta (model-sym rel-name opts)
  "Resolve `(PIVOT-TBL FK RK LOCAL-KEY REL-PK TARGET-MOD)' for `belongs-to-many'."
  (let* ((target-model (or (plist-get opts :model)
                           (intern (string-trim-right (symbol-name rel-name) "s"))))
         (m1 (laravel-symbol-to-snake model-sym))
         (m2 (laravel-symbol-to-snake target-model))
         (default-pivot (string-join (sort (list m1 m2) #'string<) "_"))
         (pivot-tbl (laravel--quote-ident (or (plist-get opts :pivot) default-pivot)))
         (fk (or (plist-get opts :foreign-key) (intern (concat m1 "_id"))))
         (rk (or (plist-get opts :related-key) (intern (concat m2 "_id"))))
         (local-key (or (plist-get opts :local-key) 'id))
         (rel-pk (or (plist-get opts :related-pk) 'id)))
    (list pivot-tbl fk rk local-key rel-pk target-model)))

(defun laravel--normalize-id-list (items)
  "Normalize single item or list ITEMS (records or IDs) into a list of IDs."
  (let ((seq (if (and (listp items) (not (keywordp (car items))))
                 items
               (list items))))
    (delq nil (mapcar (lambda (x) (if (listp x) (plist-get x :id) x)) seq))))

(defun laravel-attach (record rel-name related &optional pivot-attrs)
  "Attach RELATED ID(s) or model(s) onto RECORD's `belongs-to-many' REL-NAME."
  (let* ((model-sym (or (plist-get record :_model)
                        (signal 'laravel-error '("Record lacks :_model metadata"))))
         (spec (laravel--find-relation-spec model-sym rel-name))
         (opts (cddr spec)))
    (cl-destructuring-bind (pivot-tbl fk rk local-key _rel-pk _tmod)
        (laravel--resolve-btm-meta model-sym rel-name opts)
      (let* ((owner-id (plist-get record (laravel--kw-for-col local-key)))
             (fk-kw (laravel--kw-for-col fk))
             (rk-kw (laravel--kw-for-col rk))
             (target-ids (laravel--normalize-id-list related))
             (existing (laravel-pluck
                        (laravel-where (laravel-table pivot-tbl) fk owner-id)
                        rk)))
        (dolist (tid target-ids)
          (unless (member tid existing)
            (laravel-insert
             (laravel-table pivot-tbl)
             (append (list fk-kw owner-id rk-kw tid)
                     (laravel--normalize-attrs pivot-attrs)))))
        target-ids))))

(defun laravel-detach (record rel-name &optional related)
  "Detach RELATED ID(s) (or all if nil) from RECORD's `belongs-to-many' REL-NAME."
  (let* ((model-sym (or (plist-get record :_model)
                        (signal 'laravel-error '("Record lacks :_model metadata"))))
         (spec (laravel--find-relation-spec model-sym rel-name))
         (opts (cddr spec)))
    (cl-destructuring-bind (pivot-tbl fk rk local-key _rel-pk _tmod)
        (laravel--resolve-btm-meta model-sym rel-name opts)
      (let* ((owner-id (plist-get record (laravel--kw-for-col local-key)))
             (qb (laravel-where (laravel-table pivot-tbl) fk owner-id)))
        (when related
          (setq qb (laravel-where-in qb rk (laravel--normalize-id-list related))))
        (laravel-delete qb)))))

(defun laravel-sync (record rel-name related)
  "Sync RECORD's `belongs-to-many' REL-NAME to match RELATED IDs/records.
Returns plist `(:attached IDS :detached IDS)'."
  (let* ((model-sym (or (plist-get record :_model)
                        (signal 'laravel-error '("Record lacks :_model metadata"))))
         (spec (laravel--find-relation-spec model-sym rel-name))
         (opts (cddr spec)))
    (cl-destructuring-bind (pivot-tbl fk rk local-key _rel-pk _tmod)
        (laravel--resolve-btm-meta model-sym rel-name opts)
      (let* ((owner-id (plist-get record (laravel--kw-for-col local-key)))
             (desired (delete-dups (laravel--normalize-id-list related)))
             (current (laravel-pluck
                       (laravel-where (laravel-table pivot-tbl) fk owner-id)
                       rk))
             (to-detach (cl-set-difference current desired :test #'equal))
             (to-attach (cl-set-difference desired current :test #'equal)))
        (when to-detach
          (laravel-detach record rel-name to-detach))
        (when to-attach
          (laravel-attach record rel-name to-attach))
        (list :attached to-attach :detached to-detach)))))

(defun laravel--attach-counts (model-sym rows rel-name)
  "Attach `<rel-name>_count' counts onto ROWS of MODEL-SYM."
  (if (null rows)
      rows
    (let* ((spec (laravel--find-relation-spec model-sym rel-name))
           (kind (car spec))
           (opts (cddr spec))
           (count-kw (intern (format ":%s_count" (laravel--quote-ident rel-name))))
           (counts (make-hash-table :test 'equal)))
      (if (eq kind 'belongs-to-many)
          (cl-destructuring-bind (pivot-tbl fk _rk local-key _rel-pk _tmod)
              (laravel--resolve-btm-meta model-sym rel-name opts)
            (let* ((lk-kw (laravel--kw-for-col local-key))
                   (fk-col (laravel--quote-ident fk))
                   (ids (delete-dups (delq nil (mapcar (lambda (r) (plist-get r lk-kw)) rows)))))
              (when ids
                (let* ((placeholders (mapconcat (lambda (_) "?") ids ", "))
                       (sql (format "SELECT %s AS k, COUNT(*) AS c FROM %s WHERE %s IN (%s) GROUP BY %s"
                                    fk-col pivot-tbl fk-col placeholders fk-col)))
                  (dolist (r (laravel-db-select sql ids))
                    (puthash (plist-get r :k) (plist-get r :c) counts))))
              (mapcar (lambda (r)
                        (plist-put (copy-sequence r) count-kw
                                   (gethash (plist-get r lk-kw) counts 0)))
                      rows)))
        (let* ((target-model (or (plist-get opts :model) rel-name))
               (target-meta (laravel--get-model-meta target-model))
               (fk (or (plist-get opts :foreign-key)
                       (intern (format "%s_id" model-sym))))
               (local-key (or (plist-get opts :local-key) 'id))
               (lk-kw (laravel--kw-for-col local-key))
               (fk-col (laravel--quote-ident fk))
               (ids (delete-dups (delq nil (mapcar (lambda (r) (plist-get r lk-kw)) rows)))))
          (when ids
            (let* ((placeholders (mapconcat (lambda (_) "?") ids ", "))
                   (sql (format "SELECT %s AS k, COUNT(*) AS c FROM %s WHERE %s IN (%s) GROUP BY %s"
                                fk-col (laravel-model-meta-table target-meta)
                                fk-col placeholders fk-col)))
              (dolist (r (laravel-db-select sql ids))
                (puthash (plist-get r :k) (plist-get r :c) counts))))
          (mapcar (lambda (r)
                    (plist-put (copy-sequence r) count-kw
                               (gethash (plist-get r lk-kw) counts 0)))
                  rows))))))

(defun laravel--hydrate-model-rows (qb rows)
  "Tag ROWS with `:_model', apply eager loads and relation counts for QB."
  (let* ((model-sym (laravel-query-builder-model qb))
         (tagged (mapcar (lambda (r) (plist-put (copy-sequence r) :_model model-sym))
                         rows)))
    (dolist (rel (laravel-query-builder-eager-loads qb))
      (setq tagged (laravel--eager-load-into model-sym tagged rel)))
    (dolist (rel (laravel-query-builder-with-counts qb))
      (setq tagged (laravel--attach-counts model-sym tagged rel)))
    tagged))

(setq laravel-post-query-hook #'laravel--hydrate-model-rows)

;;; Factories

(defvar laravel--factory-seq 0
  "Monotonic sequence counter for factories.")

(defmacro laravel-deffactory (model-sym definition-fn)
  "Register a factory DEFINITION-FN `(fn seq)' for MODEL-SYM."
  (declare (indent 1))
  `(puthash ',model-sym ,definition-fn laravel--registered-factories))

(defun laravel-factory (model-sym &rest opts)
  "Build or create records for MODEL-SYM using its registered factory.
OPTS supports `:count', `:state' (plist/fn), and `:make' (skip DB)."
  (let* ((def-fn (or (and laravel-current-app
                          (gethash model-sym (laravel-app-factories laravel-current-app)))
                     (gethash model-sym laravel--registered-factories)
                     (signal 'laravel-error (list (format "No factory registered for %S" model-sym)))))
         (count (plist-get opts :count))
         (state (plist-get opts :state))
         (make-only (plist-get opts :make))
         (build-one
          (lambda ()
            (cl-incf laravel--factory-seq)
            (let ((attrs (funcall def-fn laravel--factory-seq)))
              (when state
                (setq attrs (if (functionp state)
                                (funcall state attrs)
                              (let ((merged (copy-sequence attrs))
                                    (cur state))
                                (while cur
                                  (setq merged (plist-put merged (car cur) (cadr cur)))
                                  (setq cur (cddr cur)))
                                merged))))
              (if make-only
                  attrs
                (laravel-model-create model-sym attrs))))))
    (if count
        (cl-loop repeat count collect (funcall build-one))
      (funcall build-one))))
(setq laravel-json-preprocessor #'laravel-model-serialize)

(provide 'laravel-model)
;;; laravel-model.el ends here
