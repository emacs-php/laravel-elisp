;;; laravel-broadcast.el --- RFC 6455 WebSockets, channels, and broadcasting -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Friends of Emacs-PHP development
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Implements an RFC 6455 WebSocket upgrade & framing layer on top of
;; `laravel-serve', along with Laravel-style channel authorization
;; (`laravel-channels'), public/private/presence channels, client whisper
;; events, and `(laravel-broadcast ...)' event publishing.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'json)
(require 'laravel-core)
(require 'laravel-crypt)
(require 'laravel-http)

(defconst laravel-ws--guid "258EAFA5-E914-47DA-95CA-C5AB0DC85B11"
  "RFC 6455 WebSocket handshake magic GUID.")

;;; RFC 6455 Handshake & Frame Codec

(defun laravel-ws-accept-key (client-key)
  "Compute RFC 6455 `Sec-WebSocket-Accept' value from CLIENT-KEY."
  (let ((digest (secure-hash 'sha1
                             (concat (string-trim client-key) laravel-ws--guid)
                             nil nil t)))
    (base64-encode-string digest t)))

(defun laravel-ws-encode-frame (opcode payload &optional masked)
  "Encode OPCODE and PAYLOAD string into an RFC 6455 unibyte frame.
When MASKED is non-nil (for WebSocket clients), apply a random 4-byte mask."
  (let* ((bytes (if (multibyte-string-p payload)
                    (encode-coding-string payload 'utf-8)
                  (or payload "")))
         (len (length bytes))
         (mask-bit (if masked #x80 0))
         (header (list (logior #x80 (logand opcode #x0f)))))
    (cond
     ((< len 126)
      (push (logior mask-bit len) header))
     ((< len 65536)
      (push (logior mask-bit 126) header)
      (push (logand (ash len -8) #xff) header)
      (push (logand len #xff) header))
     (t
      (push (logior mask-bit 127) header)
      (dotimes (i 8)
        (push (logand (ash len (* -8 (- 7 i))) #xff) header))))
    (let ((head-str (apply #'unibyte-string (nreverse header))))
      (if (not masked)
          (concat head-str bytes)
        (let ((mask (laravel-random-bytes 4))
              (masked-bytes (make-string len 0)))
          (dotimes (i len)
            (aset masked-bytes i (logxor (aref bytes i) (aref mask (% i 4)))))
          (concat head-str mask masked-bytes))))))

(defun laravel-ws-decode-frames (buf)
  "Decode complete RFC 6455 frames from unibyte BUF.
Returns `(FRAMES . REST)' with each frame `(:opcode OP :payload BYTES :fin P)'."
  (let ((pos 0)
        (total (length buf))
        (frames nil)
        (done nil))
    (while (and (not done) (<= (+ pos 2) total))
      (let* ((b0 (aref buf pos))
             (b1 (aref buf (1+ pos)))
             (fin-p (not (zerop (logand b0 #x80))))
             (opcode (logand b0 #x0f))
             (masked-p (not (zerop (logand b1 #x80))))
             (len7 (logand b1 #x7f))
             (cur (+ pos 2))
             (payload-len nil))
        (cond
         ((< len7 126)
          (setq payload-len len7))
         ((= len7 126)
          (if (> (+ cur 2) total)
              (setq done t)
            (setq payload-len (logior (ash (aref buf cur) 8)
                                      (aref buf (1+ cur)))
                  cur (+ cur 2))))
         (t
          (if (> (+ cur 8) total)
              (setq done t)
            (let ((acc 0))
              (dotimes (i 8)
                (setq acc (logior (ash acc 8) (aref buf (+ cur i)))))
              (setq payload-len acc
                    cur (+ cur 8))))))
        (unless done
          (let ((need (+ cur (if masked-p 4 0) payload-len)))
            (if (> need total)
                (setq done t)
              (let ((mask (when masked-p (substring buf cur (+ cur 4))))
                    (data-start (+ cur (if masked-p 4 0)))
                    (out (make-string payload-len 0)))
                (dotimes (i payload-len)
                  (let ((byte (aref buf (+ data-start i))))
                    (aset out i (if masked-p
                                    (logxor byte (aref mask (% i 4)))
                                  byte))))
                (push (list :opcode opcode :payload out :fin fin-p) frames)
                (setq pos need)))))))
    (cons (nreverse frames) (substring buf pos))))

;;; Channel Registry & Authorization

(defun laravel--compile-channel-pattern (pattern)
  "Compile channel PATTERN like \"chat.{room}\" into `(REGEXP . PARAM-SYMS)'."
  (let ((pos 0)
        (re "\\`")
        (params nil))
    (while (string-match "{\\([A-Za-z0-9_-]+\\)}" pattern pos)
      (let ((start (match-beginning 0))
            (end (match-end 0))
            (psym (intern (match-string 1 pattern))))
        (setq re (concat re (regexp-quote (substring pattern pos start)) "\\([^.]+\\)"))
        (push psym params)
        (setq pos end)))
    (setq re (concat re (regexp-quote (substring pattern pos)) "\\'"))
    (cons re (nreverse params))))

(defun laravel-channel-register (kind pattern &optional auth-fn app)
  "Register a broadcast channel of KIND (`public', `private', `presence').
PATTERN uses `{param}' placeholders; AUTH-FN checks access."
  (let* ((a (laravel-app app))
         (compiled (laravel--compile-channel-pattern pattern))
         (entry (list :kind kind
                      :pattern pattern
                      :regexp (car compiled)
                      :params (cdr compiled)
                      :auth auth-fn)))
    (setf (laravel-app-broadcast-channels a)
          (append (laravel-app-broadcast-channels a) (list entry)))
    entry))

(defmacro laravel-channels (&rest forms)
  "Declare broadcast channels using FORMS (`public', `private', `presence')."
  (declare (indent 0))
  `(progn
     ,@(mapcar (lambda (f)
                 (pcase f
                   (`(public ,pat)
                    `(laravel-channel-register 'public ,pat nil))
                   (`(private ,pat ,fn)
                    `(laravel-channel-register 'private ,pat ,fn))
                   (`(presence ,pat ,fn)
                    `(laravel-channel-register 'presence ,pat ,fn))
                   (_ f)))
               forms)))

(defun laravel--match-channel (channel-name app)
  "Match CHANNEL-NAME against registered channel rules on APP."
  (cl-loop for entry in (laravel-app-broadcast-channels app)
           when (string-match (plist-get entry :regexp) channel-name)
           return
           (let ((params nil)
                 (idx 1))
             (dolist (p (plist-get entry :params))
               (push (cons p (match-string idx channel-name)) params)
               (setq idx (1+ idx)))
             (cons entry (nreverse params)))))

;;; Pub/Sub & Presence Management

(defun laravel-ws-send-json (socket payload)
  "Send PAYLOAD plist as a WebSocket JSON text frame to SOCKET."
  (when (process-live-p socket)
    (let* ((json (laravel-json-encode payload))
           (frame (laravel-ws-encode-frame #x1 json nil)))
      (process-send-string socket frame))))

(defun laravel-broadcast-members (channel &optional app)
  "Return list of active presence member plists on CHANNEL for APP."
  (let* ((a (laravel-app app))
         (ch (if (symbolp channel) (symbol-name channel) channel))
         (entries (gethash ch (laravel-app-ws-presence a))))
    (mapcar #'cdr entries)))

(defun laravel-broadcast (channel event-name &optional data app except-socket)
  "Broadcast EVENT-NAME with DATA on CHANNEL to subscribed WebSocket clients.
Skips EXCEPT-SOCKET if provided."
  (let* ((a (laravel-app app))
         (ch (if (symbolp channel) (symbol-name channel) channel))
         (ev (if (symbolp event-name) (symbol-name event-name) event-name))
         (fake (gethash 'broadcasts (laravel-app-fakes a))))
    (if fake
        (puthash 'broadcasts
                 (append (if (eq fake t) nil fake)
                         (list (list :channel ch :event ev :data data)))
                 (laravel-app-fakes a))
      (let* ((subs (gethash ch (laravel-app-ws-subscribers a)))
             (payload (list :event ev :channel ch :data data))
             (frame (laravel-ws-encode-frame #x1 (laravel-json-encode payload) nil))
             (live nil))
        (dolist (sock subs)
          (when (process-live-p sock)
            (push sock live)
            (unless (eq sock except-socket)
              (process-send-string sock frame))))
        (puthash ch (nreverse live) (laravel-app-ws-subscribers a))))
    data))

(defun laravel--ws-remove-from-channel (socket ch app)
  "Remove SOCKET from channel CH on APP and notify presence peers if applicable."
  (let* ((subs-tbl (laravel-app-ws-subscribers app))
         (pres-tbl (laravel-app-ws-presence app))
         (subs (remq socket (gethash ch subs-tbl))))
    (if subs
        (puthash ch subs subs-tbl)
      (remhash ch subs-tbl))
    (let* ((pres (gethash ch pres-tbl))
           (entry (assq socket pres)))
      (when entry
        (let ((rest (cl-remove-if (lambda (kv) (eq (car kv) socket)) pres)))
          (if rest
              (puthash ch rest pres-tbl)
            (remhash ch pres-tbl)))
        (laravel-broadcast ch "member_removed" (cdr entry) app socket)))))

(defun laravel--ws-disconnect (socket)
  "Clean up all channel subscriptions for disconnected WebSocket SOCKET."
  (let ((app (process-get socket 'laravel-app))
        (channels (process-get socket 'laravel-ws-channels)))
    (when app
      (dolist (ch channels)
        (laravel--ws-remove-from-channel socket ch app)))
    (process-put socket 'laravel-ws-channels nil)))

(defun laravel--ws-authorize-subscription (socket ch data app)
  "Authorize SOCKET subscribing to CH with DATA on APP.
Returns `(OK-P . MEMBER-INFO-OR-ERROR)'."
  (let ((matched (laravel--match-channel ch app)))
    (if (null matched)
        ;; Default: allow public channels without `private-' / `presence-' prefix
        (if (or (string-prefix-p "private-" ch)
                (string-prefix-p "presence-" ch))
            (cons nil "Unauthorized channel")
          (cons t nil))
      (let* ((entry (car matched))
             (params (cdr matched))
             (kind (plist-get entry :kind))
             (auth-fn (plist-get entry :auth))
             (user (process-get socket 'laravel-ws-user)))
        (pcase kind
          ('public (cons t nil))
          ('private
           (if (and auth-fn (funcall auth-fn user params data))
               (cons t nil)
             (cons nil "Forbidden private channel")))
          ('presence
           (let ((member (and auth-fn (funcall auth-fn user params data))))
             (if member
                 (cons t member)
               (cons nil "Forbidden presence channel"))))
          (_ (cons nil "Unknown channel type")))))))

(defun laravel--ws-handle-json-message (socket msg app)
  "Handle parsed JSON command MSG from WebSocket SOCKET on APP."
  (let ((ev (plist-get msg :event))
        (ch (plist-get msg :channel))
        (data (plist-get msg :data)))
    (cond
     ((equal ev "ping")
      (laravel-ws-send-json socket '(:event "pong")))

     ((and (equal ev "subscribe") (stringp ch))
      (let ((auth (laravel--ws-authorize-subscription socket ch data app)))
        (if (not (car auth))
            (laravel-ws-send-json socket
                                  (list :event "subscription_error"
                                        :channel ch
                                        :data (list :message (cdr auth))))
          (let* ((subs-tbl (laravel-app-ws-subscribers app))
                 (cur (gethash ch subs-tbl)))
            (unless (memq socket cur)
              (puthash ch (append cur (list socket)) subs-tbl))
            (let ((sock-chs (process-get socket 'laravel-ws-channels)))
              (unless (member ch sock-chs)
                (process-put socket 'laravel-ws-channels (append sock-chs (list ch)))))
            (when (cdr auth)
              (let* ((pres-tbl (laravel-app-ws-presence app))
                     (pres (cl-remove-if (lambda (kv) (eq (car kv) socket))
                                         (gethash ch pres-tbl))))
                (puthash ch (append pres (list (cons socket (cdr auth)))) pres-tbl)
                (laravel-broadcast ch "member_added" (cdr auth) app socket)))
            (let ((members (laravel-broadcast-members ch app)))
              (laravel-ws-send-json
               socket
               (list :event "subscribed"
                     :channel ch
                     :data (if members (list :members members) nil))))))))

     ((and (equal ev "unsubscribe") (stringp ch))
      (laravel--ws-remove-from-channel socket ch app)
      (process-put socket 'laravel-ws-channels
                   (remove ch (process-get socket 'laravel-ws-channels)))
      (laravel-ws-send-json socket (list :event "unsubscribed" :channel ch)))

     ((and (stringp ev) (string-prefix-p "client-" ev) (stringp ch))
      (when (memq socket (gethash ch (laravel-app-ws-subscribers app)))
        (laravel-broadcast ch ev data app socket))))))

(defun laravel--ws-process-frames (socket chunk)
  "Decode and dispatch RFC 6455 frames arriving on SOCKET in CHUNK."
  (let* ((app (process-get socket 'laravel-app))
         (buf (concat (or (process-get socket 'laravel-ws-buffer) "") chunk))
         (decoded (laravel-ws-decode-frames buf))
         (frames (car decoded))
         (rest (cdr decoded)))
    (process-put socket 'laravel-ws-buffer rest)
    (dolist (frame frames)
      (let ((op (plist-get frame :opcode))
            (payload (plist-get frame :payload)))
        (pcase op
          (#x1
           (let* ((text (decode-coding-string payload 'utf-8))
                  (msg (condition-case nil
                           (json-parse-string text :object-type 'plist
                                              :array-type 'list
                                              :null-object nil
                                              :false-object :json-false)
                         (error nil))))
             (when msg
               (laravel--ws-handle-json-message socket msg app))))
          (#x8
           (when (process-live-p socket)
             (process-send-string socket (laravel-ws-encode-frame #x8 "" nil))
             (laravel--ws-disconnect socket)
             (delete-process socket)))
          (#x9
           (when (process-live-p socket)
             (process-send-string socket (laravel-ws-encode-frame #xA payload nil))))
          (_ nil))))))

(defun laravel--ws-handle-upgrade (client app req leftover)
  "Complete RFC 6455 WebSocket handshake on CLIENT for APP and REQ."
  (let ((ws-key (laravel-request-header "sec-websocket-key" nil req)))
    (if (null ws-key)
        (when (process-live-p client)
          (process-send-string
           client
           (laravel-format-http-response
            (laravel-response-text "Missing Sec-WebSocket-Key" 400)))
          (delete-process client))
      (let* ((accept (laravel-ws-accept-key ws-key))
             (resp (concat
                    "HTTP/1.1 101 Switching Protocols\r\n"
                    "Upgrade: websocket\r\n"
                    "Connection: Upgrade\r\n"
                    (format "Sec-WebSocket-Accept: %s\r\n\r\n" accept))))
        (process-put client 'laravel-ws-active t)
        (process-put client 'laravel-ws-buffer "")
        (process-put client 'laravel-ws-channels nil)
        (process-put client 'laravel-app app)
        (when (process-live-p client)
          (process-send-string client resp))
        (when (and leftover (not (string-empty-p leftover)))
          (laravel--ws-process-frames client leftover))))))

(setq laravel-ws-upgrade-hook #'laravel--ws-handle-upgrade
      laravel-ws-frame-hook #'laravel--ws-process-frames
      laravel-ws-close-hook #'laravel--ws-disconnect)

(provide 'laravel-broadcast)
;;; laravel-broadcast.el ends here
