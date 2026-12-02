import auth from './auth.js';

function isPushSupported() {
    return typeof window !== 'undefined' &&
        'serviceWorker' in navigator &&
        'PushManager' in window &&
        'Notification' in window;
}

// Convert a Base64-URL VAPID public key into a Uint8Array for PushManager.subscribe
function urlBase64ToUint8Array(base64String) {
    const padding = '='.repeat((4 - base64String.length % 4) % 4);
    const base64 = (base64String + padding).replace(/-/g, '+').replace(/_/g, '/');
    const rawData = window.atob(base64);
    const outputArray = new Uint8Array(rawData.length);
    for (let i = 0; i < rawData.length; ++i) {
        outputArray[i] = rawData.charCodeAt(i);
    }
    return outputArray;
}

function keysEqual(a, b) {
    if (!a || !b || a.length !== b.length) return false;
    for (let i = 0; i < a.length; i++) {
        if (a[i] !== b[i]) return false;
    }
    return true;
}

const PUSH_META_CACHE = 'lisp-chat-push-meta';
const PUSH_SESSION_KEY = '/__lisp_chat_push_session__';

async function savePushSessionMeta(sessionId) {
    if (typeof caches === 'undefined' || !sessionId) return;
    try {
        const cache = await caches.open(PUSH_META_CACHE);
        await cache.put(
            PUSH_SESSION_KEY,
            new Response(JSON.stringify({ sessionId }), {
                headers: { 'Content-Type': 'application/json' }
            })
        );
    } catch (e) {
        // Ignore Cache API errors (e.g., private browsing restrictions)
    }
}

async function clearPushSessionMeta() {
    if (typeof caches === 'undefined') return;
    try {
        const cache = await caches.open(PUSH_META_CACHE);
        await cache.delete(PUSH_SESSION_KEY);
    } catch (e) {
        // Ignore Cache API errors
    }
}

async function clearChannelNotifications(channel) {
    if (!isPushSupported() || !channel) return;
    try {
        const reg = await navigator.serviceWorker.ready;
        const rawLower = channel.toLowerCase();
        const isDmTarget = rawLower.startsWith('dm:');
        const dmPeer = isDmTarget ? rawLower.slice(3).replace(/^@/, '') : '';
        const normalized = isDmTarget
            ? rawLower
            : (rawLower.startsWith('#') ? rawLower : '#' + rawLower);
        const notifications = await reg.getNotifications();
        let remaining = 0;
        notifications.forEach((n) => {
            const nChan = (n.data && n.data.channel ? n.data.channel : '').toLowerCase();
            const nFrom = (n.data && n.data.from ? n.data.from : '').replace(/^@/, '').toLowerCase();
            const nTag = (n.tag || '').toLowerCase();
            const channelBare = normalized.replace(/^#/, '');
            const matches = isDmTarget
                ? (nChan === normalized || (nChan.startsWith('dm:') && dmPeer && nFrom === dmPeer) || (dmPeer && nTag === 'lisp-chat-dm:' + dmPeer))
                : (nChan === normalized || nTag === 'lisp-chat-' + normalized || nTag === 'lisp-chat-' + channelBare || nTag.startsWith('lisp-chat-' + channelBare + ':'));
            if (matches) {
                n.close();
            } else {
                const count = n.data && typeof n.data.count === 'number' && Number.isFinite(n.data.count) && n.data.count > 0
                    ? n.data.count
                    : 1;
                remaining += count;
            }
        });
        if (typeof navigator.setAppBadge === 'function') {
            if (remaining > 0) {
                await navigator.setAppBadge(remaining);
            } else if (typeof navigator.clearAppBadge === 'function') {
                await navigator.clearAppBadge();
            }
        }
    } catch (e) {
        // Ignore notification cleanup errors
    }
}

async function getActiveRegistration() {
    await navigator.serviceWorker.register('./sw.js');
    return navigator.serviceWorker.ready;
}

async function subscribeAndRegister(requestPermissionIfDefault = false) {
    if (!isPushSupported()) {
        return { ok: false, reason: 'unsupported' };
    }

    try {
        if (Notification.permission === 'denied') {
            return { ok: false, reason: 'denied' };
        }
        if (Notification.permission === 'default') {
            if (!requestPermissionIfDefault) {
                return { ok: false, reason: 'default' };
            }
            const perm = await Notification.requestPermission();
            if (perm !== 'granted') {
                return { ok: false, reason: perm };
            }
        }

        const swReg = await getActiveRegistration();

        // Fetch current VAPID public key from server
        const vKeyReq = await fetch('/api/notifications/vapid-public-key', { cache: 'no-store' });
        if (!vKeyReq.ok) {
            return { ok: false, reason: 'vapid-key-unavailable' };
        }
        const vKey = (await vKeyReq.text()).trim();
        if (!vKey) {
            return { ok: false, reason: 'vapid-key-empty' };
        }
        const currentKeyArray = urlBase64ToUint8Array(vKey);

        // Reuse existing browser subscription if its applicationServerKey still matches
        let subscription = await swReg.pushManager.getSubscription();
        if (subscription) {
            const existingKey = subscription.options && subscription.options.applicationServerKey
                ? new Uint8Array(subscription.options.applicationServerKey)
                : null;
            if (!keysEqual(currentKeyArray, existingKey)) {
                await subscription.unsubscribe();
                subscription = null;
            }
        }

        if (!subscription) {
            subscription = await swReg.pushManager.subscribe({
                userVisibleOnly: true,
                applicationServerKey: currentKeyArray
            });
        }

        const sessionId = auth.getSessionId();
        const resp = await fetch(`/api/notifications/subscribe-push?session_id=${encodeURIComponent(sessionId)}`, {
            method: 'POST',
            body: JSON.stringify(subscription),
            headers: { 'Content-Type': 'application/json' }
        });

        if (!resp.ok) {
            return { ok: false, reason: 'server-error' };
        }
        await savePushSessionMeta(sessionId);
        return { ok: true };
    } catch (err) {
        console.error('Web push setup failed:', err);
        return { ok: false, reason: err && err.message ? err.message : 'error' };
    }
}

async function enablePushNotifications() {
    return subscribeAndRegister(true);
}

async function syncPushSubscription() {
    // Only auto-sync silently when permission was already granted by the user
    if (!isPushSupported() || Notification.permission !== 'granted') {
        return { ok: false, reason: 'not-granted' };
    }
    return subscribeAndRegister(false);
}

async function disablePushNotifications() {
    if (!isPushSupported()) {
        return { ok: false, reason: 'unsupported' };
    }
    try {
        const swReg = await getActiveRegistration();
        const subscription = await swReg.pushManager.getSubscription();
        const endpoint = subscription ? subscription.endpoint : null;
        if (subscription) {
            await subscription.unsubscribe();
        }
        const sessionId = auth.getSessionId();
        await fetch(`/api/notifications/unsubscribe-push?session_id=${encodeURIComponent(sessionId)}`, {
            method: 'POST',
            body: JSON.stringify(endpoint ? { endpoint } : {}),
            headers: { 'Content-Type': 'application/json' }
        });
        await clearPushSessionMeta();
        return { ok: true };
    } catch (err) {
        console.error('Web push unsubscribe failed:', err);
        return { ok: false, reason: err && err.message ? err.message : 'error' };
    }
}

export default {
    isPushSupported,
    urlBase64ToUint8Array,
    enablePushNotifications,
    syncPushSubscription,
    disablePushNotifications,
    clearChannelNotifications
};
