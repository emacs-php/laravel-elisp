;;; rooms.el --- Chat room listing and real-time WebSocket UI handlers -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel)

(defconst chat--css
  "body{font-family:system-ui,-apple-system,sans-serif;max-width:920px;margin:1.5rem auto;padding:0 1rem;background:#f4f5f7;color:#1f2937}
.layout{display:grid;grid-template-columns:1fr 220px;gap:1rem}
.card{background:#fff;border:1px solid #e5e7eb;border-radius:8px;padding:1rem;box-shadow:0 1px 2px rgba(0,0,0,.04)}
#messages{height:380px;overflow-y:auto;border:1px solid #e5e7eb;border-radius:6px;padding:.75rem;margin-bottom:.75rem;background:#fafafa}
.msg{margin-bottom:.5rem;line-height:1.4}
.msg-sender{font-weight:700;color:#2563eb}
.msg-time{font-size:.75rem;color:#6b7280;margin-left:.4rem}
.row{display:flex;gap:.5rem;align-items:center}
input[type=text]{padding:.5rem .65rem;border:1px solid #d1d5db;border-radius:6px;font-size:.95rem}
button{padding:.55rem .95rem;border:0;border-radius:6px;background:#2563eb;color:#fff;cursor:pointer}
.status{font-size:.85rem;color:#059669;margin-bottom:.5rem}
.typing{font-size:.82rem;color:#6b7280;min-height:1.2rem;margin-bottom:.4rem}"
  "Stylesheet for the real-time WebSocket chat UI.")

(defun chat--client-script (room-slug csrf-token)
  "Generate browser WebSocket JS for ROOM-SLUG and CSRF-TOKEN."
  (format "
(function() {
  const roomSlug = %S;
  const csrfToken = %S;
  const msgBox = document.getElementById('messages');
  const membersBox = document.getElementById('members');
  const statusEl = document.getElementById('ws-status');
  const typingEl = document.getElementById('typing');
  const senderEl = document.getElementById('sender');
  const bodyEl = document.getElementById('body');
  const formEl = document.getElementById('chat-form');

  const proto = location.protocol === 'https:' ? 'wss://' : 'ws://';
  const ws = new WebSocket(proto + location.host + '/ws');
  const members = new Map();

  function escapeHtml(s) {
    return String(s).replace(/[&<>\"']/g, c => ({'&':'&amp;','<':'&lt;','>':'&gt;','\"':'&quot;',\"'\":'&#39;'}[c]));
  }
  function appendMsg(m) {
    const div = document.createElement('div');
    div.className = 'msg';
    div.innerHTML = '<span class=\"msg-sender\">' + escapeHtml(m.sender) + '</span>' +
      '<span class=\"msg-time\">' + escapeHtml(m.created_at || '') + '</span><div>' +
      escapeHtml(m.body) + '</div>';
    msgBox.appendChild(div);
    msgBox.scrollTop = msgBox.scrollHeight;
  }
  function renderMembers() {
    membersBox.innerHTML = '';
    for (const name of members.values()) {
      const li = document.createElement('li');
      li.textContent = name;
      membersBox.appendChild(li);
    }
  }

  ws.addEventListener('open', () => {
    statusEl.textContent = 'Connected (WebSocket)';
    ws.send(JSON.stringify({ event: 'subscribe', channel: 'chat.' + roomSlug }));
    ws.send(JSON.stringify({
      event: 'subscribe',
      channel: 'presence.chat.' + roomSlug,
      data: { name: senderEl.value || 'Guest' }
    }));
  });

  ws.addEventListener('message', (ev) => {
    const pkt = JSON.parse(ev.data);
    if (pkt.event === 'message-created' && pkt.channel === 'chat.' + roomSlug) {
      appendMsg(pkt.data);
    } else if (pkt.event === 'subscribed' && pkt.channel === 'presence.chat.' + roomSlug) {
      members.clear();
      ((pkt.data && pkt.data.members) || []).forEach(m => members.set(m.name, m.name));
      renderMembers();
    } else if (pkt.event === 'member_added') {
      if (pkt.data && pkt.data.name) members.set(pkt.data.name, pkt.data.name);
      renderMembers();
    } else if (pkt.event === 'member_removed') {
      if (pkt.data && pkt.data.name) members.delete(pkt.data.name);
      renderMembers();
    } else if (pkt.event === 'client-typing' && pkt.data && pkt.data.name) {
      typingEl.textContent = pkt.data.name + ' is typing...';
      setTimeout(() => { typingEl.textContent = ''; }, 1500);
    }
  });

  bodyEl.addEventListener('input', () => {
    if (ws.readyState === WebSocket.OPEN) {
      ws.send(JSON.stringify({
        event: 'client-typing',
        channel: 'chat.' + roomSlug,
        data: { name: senderEl.value || 'Guest' }
      }));
    }
  });

  formEl.addEventListener('submit', async (e) => {
    e.preventDefault();
    const body = bodyEl.value.trim();
    if (!body) return;
    const res = await fetch('/rooms/' + encodeURIComponent(roomSlug) + '/messages', {
      method: 'POST',
      headers: {
        'Content-Type': 'application/json',
        'Accept': 'application/json',
        'X-CSRF-TOKEN': csrfToken
      },
      body: JSON.stringify({ sender: senderEl.value || 'Guest', body })
    });
    if (res.ok) {
      bodyEl.value = '';
    }
  });
})();
" room-slug csrf-token))

(laravel-defhandler chat-rooms-index (req)
  "List available chat rooms."
  (let ((rooms (laravel-get (laravel-order-by (room-query) 'id 'asc))))
    (laravel-respond
      :req req
      :json (list :rooms rooms)
      :html (laravel-html
             (raw "<!doctype html>")
             (html :lang "ja"
                   (head
                    (meta :charset "utf-8")
                    (title "Laravel-Elisp WebSocket Chat")
                    (style (raw chat--css)))
                   (body
                    (h1 "Laravel-Elisp Real-time Chat")
                    (div :class "card"
                         (h2 "Chat Rooms")
                         (ul
                          (each (r rooms)
                            (let-plist (slug name (description "")) r
                              (li (a :href (format "/rooms/%s" slug) name)
                                  " — "
                                  description)))))))))))

(laravel-defhandler chat-rooms-show (req)
  "Show chat room, message history, and live WebSocket chat client."
  (:route-models ((room room)))
  (let ((messages (laravel-get
                   (laravel-order-by
                    (laravel-where (message-query) 'room_id (plist-get room :id))
                    'id 'asc))))
    (laravel-respond
      :req req
      :json (list :room room :messages messages)
      :html (laravel-let-plist (slug name) room
              (let ((tok (laravel-csrf-token req)))
                (laravel-html
                 (raw "<!doctype html>")
                 (html :lang "ja"
                       (head
                        (meta :charset "utf-8")
                        (title (format "%s - Laravel-Elisp Chat" name))
                        (style (raw chat--css)))
                       (body
                        (p (a :href "/" "← Rooms"))
                        (h1 name)
                        (div :id "ws-status" :class "status" "Connecting WebSocket...")
                        (div :class "layout"
                             (div :class "card"
                                  (div :id "messages"
                                       (each (m messages)
                                         (let-plist (sender (created-at "") body) m
                                           (div :class "msg"
                                                (span :class "msg-sender" sender)
                                                (span :class "msg-time" created-at)
                                                (div body)))))
                                  (div :id "typing" :class "typing")
                                  (form :id "chat-form" :class "row"
                                        (input :type "text" :id "sender" :value "EmacsUser"
                                               :placeholder "Name" :style "width:130px")
                                        (input :type "text" :id "body" :placeholder "Type a message..."
                                               :style "flex:1")
                                        (button :type "submit" "Send")))
                             (div :class "card"
                                  (h3 :style "margin-top:0" "Online")
                                  (ul :id "members" :style "padding-left:1.1rem")))
                        (script (raw (chat--client-script slug tok)))))))))))

(provide 'chat-handler-rooms)
;;; rooms.el ends here
