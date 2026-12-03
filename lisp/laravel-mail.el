;;; laravel-mail.el --- Mailables and multi-channel Notifications -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Friends of Emacs-PHP development
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Provides `laravel-defmailable', `laravel-mail-send', `laravel-mail-queue'
;; (`log', `memory', `resend', and custom transports), and multi-channel
;; `laravel-defnotification' / `laravel-notify' (`mail', `database',
;; `broadcast', and `slack' channels).

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'json)
(require 'laravel-core)
(require 'laravel-http)
(require 'laravel-http-client)
(require 'laravel-db)
(require 'laravel-view)
(require 'laravel-async)
(require 'laravel-broadcast)

(defvar laravel--custom-mailers (make-hash-table :test 'equal)
  "Registry of custom mail transport functions `(fn message app)'.")

(defun laravel-register-mailer (name fn)
  "Register custom mail transport NAME invoking FN `(fn message app)'."
  (puthash (if (symbolp name) (symbol-name name) name) fn laravel--custom-mailers))

(defun laravel--normalize-recipients (val)
  "Normalize recipient spec VAL (email, user plist, or list) to string list."
  (cond
   ((null val) nil)
   ((stringp val) (list val))
   ((and (listp val) (keywordp (car val)))
    (let ((em (plist-get val :email)))
      (when em (list em))))
   ((listp val)
    (apply #'append (mapcar #'laravel--normalize-recipients val)))
   (t (list (format "%s" val)))))

(defmacro laravel-defmailable (name params &rest body)
  "Define a mailable constructor NAME with PARAMS returning a message plist."
  (declare (indent 2) (doc-string 3))
  (let ((doc (when (and (stringp (car body)) (cdr body))
               (pop body))))
    `(defun ,name ,params
       ,@(when doc (list doc))
       (let ((msg (progn ,@body)))
         (plist-put (copy-sequence msg) :_mailable ',name)))))

(defun laravel--prepare-mail-message (to mailable-or-msg opts app)
  "Normalize TO, MAILABLE-OR-MSG, and OPTS into a complete mail plist."
  (let* ((raw (copy-sequence mailable-or-msg))
         (from (or (plist-get opts :from)
                   (plist-get raw :from)
                   (laravel-env "MAIL_FROM_ADDRESS" "hello@example.com" app)))
         (to-list (or (laravel--normalize-recipients to)
                      (laravel--normalize-recipients (plist-get raw :to))))
         (cc-list (laravel--normalize-recipients
                   (or (plist-get opts :cc) (plist-get raw :cc))))
         (bcc-list (laravel--normalize-recipients
                    (or (plist-get opts :bcc) (plist-get raw :bcc))))
         (html (plist-get raw :html))
         (view-spec (plist-get raw :view)))
    (when (and (null html) view-spec)
      (setq html (laravel-view-render-string
                  (if (stringp view-spec)
                      (apply #'laravel-view view-spec (plist-get raw :view-data))
                    view-spec))))
    (list :mailable (plist-get raw :_mailable)
          :from from
          :to to-list
          :cc cc-list
          :bcc bcc-list
          :reply_to (or (plist-get opts :reply-to) (plist-get raw :reply-to))
          :subject (or (plist-get raw :subject) "(no subject)")
          :text (plist-get raw :text)
          :html html
          :attachments (plist-get raw :attachments))))

(defun laravel-mail-outbox (&optional app)
  "Return messages stored by the `memory' mailer on APP."
  (laravel-config 'mail.outbox nil (laravel-app app)))

(defun laravel--deliver-mail-message (msg mailer app)
  "Deliver prepared mail MSG via MAILER name on APP."
  (let ((driver (or mailer (laravel-env "MAIL_MAILER" "log" app))))
    (pcase driver
      ("log"
       (laravel-log 'info "Mail [%s] To: %s | Subject: %s"
                    (or (plist-get msg :mailable) "raw")
                    (string-join (plist-get msg :to) ", ")
                    (plist-get msg :subject)))
      ((or "memory" "array")
       (laravel-config-set 'mail.outbox
                           (append (laravel-mail-outbox app) (list msg))
                           app))
      ("resend"
       (let ((api-key (laravel-env "RESEND_API_KEY" "" app))
             (payload (list :from (plist-get msg :from)
                            :to (vconcat (plist-get msg :to))
                            :subject (plist-get msg :subject))))
         (when (plist-get msg :html)
           (setq payload (plist-put payload :html (plist-get msg :html))))
         (when (plist-get msg :text)
           (setq payload (plist-put payload :text (plist-get msg :text))))
         (laravel-http-post "https://api.resend.com/emails"
                            :bearer api-key
                            :json payload
                            :throw t)))
      (_
       (let ((custom (gethash driver laravel--custom-mailers)))
         (if custom
             (funcall custom msg app)
           (signal 'laravel-error
                   (list (format "Unsupported mail driver: %s" driver)))))))
    msg))

(defun laravel-mail-send (to mailable-or-msg &rest opts)
  "Send MAILABLE-OR-MSG to TO using OPTS (`:cc', `:bcc', `:from', `:mailer')."
  (let* ((a (laravel-app))
         (msg (laravel--prepare-mail-message to mailable-or-msg opts a))
         (fake (gethash 'mail (laravel-app-fakes a))))
    (if fake
        (progn
          (puthash 'mail
                   (append (if (eq fake t) nil fake) (list msg))
                   (laravel-app-fakes a))
          msg)
      (laravel--deliver-mail-message msg (plist-get opts :mailer) a))))

(laravel-defjob laravel--send-queued-mail-job (to mailable-or-msg opts)
  (apply #'laravel-mail-send to mailable-or-msg opts))

(defun laravel-mail-queue (to mailable-or-msg &rest opts)
  "Queue MAILABLE-OR-MSG to TO for background delivery."
  (let* ((a (laravel-app))
         (fake (gethash 'mail (laravel-app-fakes a))))
    (if fake
        (let ((msg (plist-put (laravel--prepare-mail-message to mailable-or-msg opts a)
                              :queued t)))
          (puthash 'mail
                   (append (if (eq fake t) nil fake) (list msg))
                   (laravel-app-fakes a))
          msg)
      (laravel-dispatch-job 'laravel--send-queued-mail-job
                            (list to mailable-or-msg opts)
                            a))))

;;; Multi-Channel Notifications

(defvar laravel--registered-notifications (make-hash-table :test 'eq)
  "Registry of notification definitions built by `laravel-defnotification'.")

(defun laravel-notifications-create-table ()
  "Create the `notifications' database table if missing."
  (laravel-schema-create 'notifications
    (lambda (table)
      (laravel-bp-id table)
      (laravel-bp-string table 'notifiable_type :default "user")
      (laravel-bp-integer table 'notifiable_id)
      (laravel-bp-string table 'type)
      (laravel-bp-text table 'data)
      (laravel-bp-timestamp table 'read_at :nullable t)
      (laravel-bp-timestamps table))))

(defmacro laravel-defnotification (name params &rest spec-plist)
  "Define a multi-channel notification NAME with PARAMS and SPEC-PLIST.
Supported keys in SPEC-PLIST (evaluated with `notifiable' in scope):
  `:via'        List of channels (`mail', `database', `broadcast', `slack')
  `:mail'       Expression returning a mailable/message plist
  `:database'   Expression returning plist data for DB storage
  `:broadcast'  Expression returning plist data for WebSocket broadcast
  `:slack'      Expression returning `(:text ... :webhook-url ...)'"
  (declare (indent 2))
  (let ((via-expr (or (plist-get spec-plist :via) ''(database)))
        (mail-expr (plist-get spec-plist :mail))
        (db-expr (or (plist-get spec-plist :database) (plist-get spec-plist :data)))
        (bc-expr (plist-get spec-plist :broadcast))
        (slack-expr (plist-get spec-plist :slack))
        (notif-sym 'notifiable))
    `(progn
       (defun ,name ,params
         ,(format "Construct `%s' notification instance." name)
         (list :_notification ',name
               :args (list ,@params)
               :build (lambda (,notif-sym)
                        (ignore ,notif-sym)
                        (list :via ,via-expr
                              :mail ,(when mail-expr `(lambda () ,mail-expr))
                              :database ,(when db-expr `(lambda () ,db-expr))
                              :broadcast ,(when bc-expr `(lambda () ,bc-expr))
                              :slack ,(when slack-expr `(lambda () ,slack-expr))))))
       (puthash ',name #',name laravel--registered-notifications)
       ',name)))

(defun laravel-notify (notifiable notification)
  "Send NOTIFICATION to NOTIFIABLE across all configured `:via' channels."
  (let* ((a (laravel-app))
         (ntype (plist-get notification :_notification))
         (built (funcall (plist-get notification :build) notifiable))
         (channels (plist-get built :via))
         (fake (gethash 'notifications (laravel-app-fakes a))))
    (if fake
        (let ((entry (list :notifiable notifiable
                           :type ntype
                           :channels channels
                           :notification notification
                           :built built)))
          (puthash 'notifications
                   (append (if (eq fake t) nil fake) (list entry))
                   (laravel-app-fakes a))
          entry)
      (dolist (ch channels)
        (pcase ch
          ('mail
           (when-let* ((fn (plist-get built :mail)))
             (laravel-mail-send notifiable (funcall fn))))
          ('database
           (let* ((fn (plist-get built :database))
                  (payload (if fn (funcall fn) nil))
                  (nid (if (listp notifiable) (plist-get notifiable :id) notifiable))
                  (model-name (symbol-name (or (and (listp notifiable)
                                                    (plist-get notifiable :_model))
                                               'user)))
                  (now (laravel-now-iso)))
             (laravel-db-execute
              (concat "INSERT INTO notifications "
                      "(notifiable_type, notifiable_id, type, data, created_at, updated_at) "
                      "VALUES (?, ?, ?, ?, ?, ?)")
              (list model-name nid (symbol-name ntype)
                    (laravel-json-encode payload) now now))))
          ('broadcast
           (let* ((fn (or (plist-get built :broadcast) (plist-get built :database)))
                  (payload (if fn (funcall fn) nil))
                  (nid (if (listp notifiable) (plist-get notifiable :id) notifiable)))
             (laravel-broadcast (format "users.%s.notifications" nid)
                                (symbol-name ntype)
                                payload)))
          ('slack
           (when-let* ((fn (plist-get built :slack))
                       (spec (funcall fn))
                       (url (or (plist-get spec :webhook-url)
                                (laravel-env "SLACK_WEBHOOK_URL" nil a))))
             (laravel-http-post url
                                :json (list :text (plist-get spec :text))
                                :throw t)))))
      notification)))

(defun laravel--hydrate-notification-row (row)
  "Parse `:data' JSON column on notification ROW into a plist."
  (let ((parsed (condition-case nil
                    (json-parse-string (or (plist-get row :data) "{}")
                                       :object-type 'plist :array-type 'list
                                       :null-object nil :false-object :json-false)
                  (error nil))))
    (plist-put (copy-sequence row) :data parsed)))

(defun laravel-notifications-for (notifiable &optional unread-only)
  "Return notifications for NOTIFIABLE (only unread when UNREAD-ONLY is non-nil)."
  (let* ((nid (if (listp notifiable) (plist-get notifiable :id) notifiable))
         (qb (laravel-where (laravel-table 'notifications) 'notifiable_id nid)))
    (when unread-only
      (setq qb (laravel-where-null qb 'read_at)))
    (mapcar #'laravel--hydrate-notification-row
            (laravel-get (laravel-order-by qb 'id 'desc)))))

(defun laravel-unread-notifications (notifiable)
  "Return unread database notifications for NOTIFIABLE."
  (laravel-notifications-for notifiable t))

(defun laravel-mark-notification-read (notification-id)
  "Mark database notification NOTIFICATION-ID as read."
  (let ((id (if (listp notification-id) (plist-get notification-id :id) notification-id)))
    (laravel-db-execute
     "UPDATE notifications SET read_at = ?, updated_at = ? WHERE id = ?"
     (list (laravel-now-iso) (laravel-now-iso) id))))

(provide 'laravel-mail)
;;; laravel-mail.el ends here
