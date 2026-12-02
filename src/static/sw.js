const CACHE_NAME = 'lisp-chat-v8';
const PUSH_META_CACHE = 'lisp-chat-push-meta';
const PUSH_SESSION_KEY = '/__lisp_chat_push_session__';
const MAX_ACCUMULATED_MESSAGES = 6;
const ASSETS = [
  './',
  './index.html',
  './style.css',
  './main.js',
  './logo.png'
];

self.addEventListener('install', (event) => {
  self.skipWaiting();
  event.waitUntil(
    caches.open(CACHE_NAME)
      .then((cache) => cache.addAll(ASSETS))
  );
});

self.addEventListener('activate', (event) => {
  // Clear old caches when a new service worker is activated to ensure users get the latest version
  event.waitUntil(
    caches.keys().then((cacheNames) => {
      return Promise.all(
        cacheNames.map((cacheName) => {
          if (cacheName !== CACHE_NAME && cacheName !== PUSH_META_CACHE) {
            return caches.delete(cacheName);
          }
        })
      );
    }).then(() => self.clients.claim())
  );
});

self.addEventListener('fetch', (event) => {
  if (event.request.method !== 'GET') return;
  
  event.respondWith(
    caches.match(event.request)
      .then((response) => response || fetch(event.request).then((fetchResponse) => {
        // Optional: Cache dynamically fetched modules if you want, but for now just pass through
        return fetchResponse;
      }))
  );
});

function getDmPeerFromUrl(urlString) {
  try {
    const parsed = new URL(urlString);
    const dm = parsed.searchParams.get('dm');
    return dm ? dm.replace(/^@/, '').toLowerCase() : '';
  } catch (e) {
    return '';
  }
}

function getChannelFromUrl(urlString) {
  try {
    const parsed = new URL(urlString);
    let ch = parsed.search.substring(1).split('&')[0];
    if (!ch || ch.includes('=')) return 'general';
    try { ch = decodeURIComponent(ch); } catch (e) { /* keep raw */ }
    return ch.replace(/^#/, '').toLowerCase();
  } catch (e) {
    return 'general';
  }
}

function urlBase64ToUint8Array(base64String) {
  const padding = '='.repeat((4 - base64String.length % 4) % 4);
  const base64 = (base64String + padding).replace(/-/g, '+').replace(/_/g, '/');
  const rawData = atob(base64);
  const outputArray = new Uint8Array(rawData.length);
  for (let i = 0; i < rawData.length; ++i) {
    outputArray[i] = rawData.charCodeAt(i);
  }
  return outputArray;
}

function getNotificationMessageCount(notification) {
  const count = notification && notification.data && notification.data.count;
  return (typeof count === 'number' && Number.isFinite(count) && count > 0) ? count : 1;
}

async function syncAppBadge() {
  if (!self.navigator || typeof self.navigator.setAppBadge !== 'function') return;
  try {
    const notifications = await self.registration.getNotifications();
    const totalUnread = notifications.reduce((sum, n) => sum + getNotificationMessageCount(n), 0);
    if (totalUnread > 0) {
      await self.navigator.setAppBadge(totalUnread);
    } else if (typeof self.navigator.clearAppBadge === 'function') {
      await self.navigator.clearAppBadge();
    }
  } catch (e) {
    // Ignore Badging API errors on unsupported platforms
  }
}

async function closeChannelNotifications(channel, from) {
  try {
    const targetLower = (channel || '').toLowerCase();
    const fromLower = (from || '').replace(/^@/, '').toLowerCase();
    const isDmTarget = targetLower.startsWith('dm:');
    const notifications = await self.registration.getNotifications();
    notifications.forEach((n) => {
      const nChan = (n.data && n.data.channel ? n.data.channel : '').toLowerCase();
      const nFrom = (n.data && n.data.from ? n.data.from : '').replace(/^@/, '').toLowerCase();
      const matches = isDmTarget
        ? (nChan === targetLower || (nChan.startsWith('dm:') && fromLower && nFrom === fromLower))
        : (nChan === targetLower);
      if (matches) {
        n.close();
      }
    });
  } catch (e) {
    // Ignore notification cleanup errors
  }
  await syncAppBadge();
}

self.addEventListener('push', function(event) {
  let title = "New mention in Lisp Chat";
  let body = "";
  let channel = "#general";
  let from = "";
  let url = null;
  if (event.data) {
    try {
      const data = event.data.json();
      if (data.title) title = data.title;
      if (data.body) body = data.body;
      if (data.channel) channel = data.channel;
      if (data.from) from = data.from;
      if (data.url) url = data.url;
    } catch (e) {
      body = event.data.text();
    }
  }
  const isDm = channel.toLowerCase().startsWith('dm:');
  const channelName = channel.replace(/^#/, '');
  const targetChannelLower = channelName.toLowerCase();
  const senderLower = from ? from.replace(/^@/, '').toLowerCase() : '';
  const targetPath = url || (isDm && from ? ('/?dm=' + encodeURIComponent(from)) : ('/?' + encodeURIComponent(channelName)));
  const now = Date.now();
  const groupTag = isDm && senderLower
    ? ('lisp-chat-dm:' + senderLower)
    : (senderLower
      ? ('lisp-chat-' + targetChannelLower + ':' + senderLower)
      : ('lisp-chat-' + targetChannelLower));

  event.waitUntil(
    clients.matchAll({ type: 'window', includeUncontrolled: true }).then(async (windowClients) => {
      const isViewingChannel = windowClients.some((client) => {
        if (!client.url.startsWith(self.location.origin)) return false;
        const active = Boolean(client.focused) && client.visibilityState === 'visible';
        if (!active) return false;
        if (isDm) {
          return Boolean(senderLower) && getDmPeerFromUrl(client.url) === senderLower;
        }
        return !getDmPeerFromUrl(client.url) && getChannelFromUrl(client.url) === targetChannelLower;
      });
      if (isViewingChannel) {
        return;
      }

      // Accumulate unread messages into the existing notification for the same sender/context
      const existingList = await self.registration.getNotifications({ tag: groupTag });
      let messages = [];
      let totalCount = 0;
      if (existingList.length > 0) {
        const existing = existingList[existingList.length - 1];
        const prevMessages = existing.data && Array.isArray(existing.data.messages)
          ? existing.data.messages.slice()
          : (existing.body ? [existing.body] : []);
        const prevCount = getNotificationMessageCount(existing);
        messages = prevMessages;
        totalCount = Math.max(prevCount, prevMessages.length);
      }

      const trimmedBody = (body || '').trim();
      if (trimmedBody) {
        messages.push(trimmedBody);
      }
      totalCount += 1;

      if (messages.length > MAX_ACCUMULATED_MESSAGES) {
        messages = messages.slice(messages.length - MAX_ACCUMULATED_MESSAGES);
      }

      const hiddenCount = Math.max(0, totalCount - messages.length);
      const displayTitle = totalCount > 1 ? (title + ' (' + totalCount + ')') : title;
      const displayBody = hiddenCount > 0
        ? ('+' + hiddenCount + ' earlier message' + (hiddenCount === 1 ? '' : 's') + '\n' + messages.join('\n'))
        : messages.join('\n');

      await self.registration.showNotification(displayTitle, {
        body: displayBody,
        icon: '/logo.png',
        badge: '/logo.png',
        tag: groupTag,
        timestamp: now,
        renotify: true,
        silent: false,
        vibrate: [150, 80, 150],
        data: {
          channel: channel,
          from: from,
          url: targetPath,
          timestamp: now,
          messages: messages,
          count: totalCount
        }
      });
      await syncAppBadge();
    })
  );
});

self.addEventListener('pushsubscriptionchange', (event) => {
  event.waitUntil((async () => {
    try {
      const cache = await caches.open(PUSH_META_CACHE);
      const metaResp = await cache.match(PUSH_SESSION_KEY);
      if (!metaResp) return;
      const meta = await metaResp.json();
      const sessionId = meta && meta.sessionId;
      if (!sessionId) return;

      let newSub = event.newSubscription;
      if (!newSub) {
        const vKeyResp = await fetch('/api/notifications/vapid-public-key', { cache: 'no-store' });
        if (!vKeyResp.ok) return;
        const vKey = (await vKeyResp.text()).trim();
        if (!vKey) return;
        newSub = await self.registration.pushManager.subscribe({
          userVisibleOnly: true,
          applicationServerKey: urlBase64ToUint8Array(vKey)
        });
      }

      if (event.oldSubscription && event.oldSubscription.endpoint &&
          event.oldSubscription.endpoint !== newSub.endpoint) {
        await fetch('/api/notifications/unsubscribe-push?session_id=' + encodeURIComponent(sessionId), {
          method: 'POST',
          headers: { 'Content-Type': 'application/json' },
          body: JSON.stringify({ endpoint: event.oldSubscription.endpoint })
        });
      }

      await fetch('/api/notifications/subscribe-push?session_id=' + encodeURIComponent(sessionId), {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify(newSub)
      });
    } catch (e) {
      // Best-effort silent re-subscription; client will also sync on next open
    }
  })());
});

self.addEventListener('notificationclick', (event) => {
  event.notification.close();
  const channel = (event.notification.data && event.notification.data.channel) || '#general';
  const from = (event.notification.data && event.notification.data.from) || '';
  const isDm = channel.toLowerCase().startsWith('dm:');
  const channelName = channel.replace(/^#/, '');
  const rawUrl = (event.notification.data && event.notification.data.url)
    || (isDm && from ? ('/?dm=' + encodeURIComponent(from)) : ('/?' + encodeURIComponent(channelName)));
  const targetUrl = new URL(rawUrl, self.location.origin).href;
  event.waitUntil(
    closeChannelNotifications(channel, from).then(() =>
      clients.matchAll({ type: 'window', includeUncontrolled: true }).then(async (windowClients) => {
        for (let i = 0; i < windowClients.length; i++) {
          const client = windowClients[i];
          if (client.url.startsWith(self.location.origin) && 'focus' in client) {
            const focused = await client.focus();
            const targetClient = focused || client;
            if (targetClient.url !== targetUrl && 'navigate' in targetClient) {
              try {
                await targetClient.navigate(targetUrl);
                return targetClient;
              } catch (e) {
                // Fallback to postMessage if navigate is not allowed
              }
            }
            targetClient.postMessage({ type: 'NAVIGATE_CHANNEL', channel: channel, from: from, url: targetUrl });
            return targetClient;
          }
        }
        if (clients.openWindow) {
          return clients.openWindow(targetUrl);
        }
      })
    )
  );
});

