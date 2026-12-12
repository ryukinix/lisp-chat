// Direct messages (1:1 DM) switcher modal triggered by /dms

import api from './api.js';
import utils from './utils.js';

let overlay = null;
let filterInput = null;
let listEl = null;
let statusEl = null;
let switchBtn = null;
let confirmPanel = null;
let confirmTextEl = null;
let confirmCancelBtn = null;
let confirmDeleteBtn = null;

let allDms = [];
let filteredItems = [];
let selectedIndex = 0;
let currentPeerName = '';
let pendingDeletePeer = null;
let onSelectCallback = null;
let onClearCallback = null;
let onSwitchToChannelsCallback = null;
let previouslyFocused = null;
let fetchToken = 0;
let openedAt = 0;
let backdropPointerDown = false;

function parseDmsResult(resultText) {
    if (!resultText) return [];
    const lines = resultText.split('\n');
    const parsed = [];

    for (const rawLine of lines) {
        const line = rawLine.trim();
        if (!line || line.toLowerCase() === 'dms:' || line.toLowerCase() === 'dms: none') continue;
        const colonIdx = line.indexOf(':');
        if (colonIdx === -1) continue;

        const rawPeer = line.slice(0, colonIdx).trim();
        const detail = line.slice(colonIdx + 1).trim();
        const peer = rawPeer.replace(/^@/, '');
        if (!peer) continue;

        const unreadMatch = detail.match(/\((\d+)\s+unread\)/i);
        const unread = unreadMatch ? parseInt(unreadMatch[1], 10) : 0;

        parsed.push({ peer, detail, unread });
    }
    return parsed;
}

function isOpen() {
    return Boolean(overlay && !overlay.hidden);
}

function hideDeleteConfirm({ restoreFocus = false } = {}) {
    pendingDeletePeer = null;
    if (confirmPanel) {
        confirmPanel.hidden = true;
    }
    if (confirmTextEl) {
        confirmTextEl.innerHTML = '';
    }
    if (restoreFocus && filterInput && isOpen()) {
        filterInput.focus();
    }
}

function showDeleteConfirm(peer) {
    if (!peer || !confirmPanel || !confirmTextEl) return;
    pendingDeletePeer = peer;
    confirmTextEl.innerHTML = `Delete all history with <span class="dm-confirm-peer">@${utils.escapeHTML(peer)}</span>? This will permanently delete the conversation for both users and is irreversible.`;
    confirmPanel.hidden = false;
    if (confirmCancelBtn && typeof confirmCancelBtn.focus === 'function') {
        confirmCancelBtn.focus();
    }
}

function closeModal() {
    if (!overlay || overlay.hidden) return;
    hideDeleteConfirm();
    overlay.hidden = true;
    document.removeEventListener('keydown', handleKeyDown);
    if (previouslyFocused && typeof previouslyFocused.focus === 'function') {
        previouslyFocused.focus();
    }
    previouslyFocused = null;
}

function selectItem(item) {
    if (!item || !item.peer) return;
    const peer = item.peer;
    const cb = onSelectCallback;
    closeModal();
    if (typeof cb === 'function') {
        cb(peer);
    }
}

function updateSelection() {
    if (!listEl) return;
    const rows = listEl.querySelectorAll('.channel-item');
    rows.forEach((row, idx) => {
        const active = idx === selectedIndex;
        row.classList.toggle('selected', active);
        row.setAttribute('aria-selected', active ? 'true' : 'false');
        if (active && typeof row.scrollIntoView === 'function') {
            row.scrollIntoView({ block: 'nearest' });
        }
    });
}

function renderList() {
    if (!listEl) return;
    const query = (filterInput ? filterInput.value : '').trim().replace(/^@/, '').toLowerCase();

    filteredItems = allDms.filter((item) => {
        if (!query) return true;
        return item.peer.toLowerCase().includes(query);
    });

    const exactMatch = query && allDms.some((item) => item.peer.toLowerCase() === query);
    if (query && !exactMatch) {
        filteredItems.push({
            peer: query,
            detail: 'start DM',
            unread: 0,
            isNew: true
        });
    }

    if (selectedIndex >= filteredItems.length) {
        selectedIndex = Math.max(0, filteredItems.length - 1);
    }

    listEl.innerHTML = '';

    if (filteredItems.length === 0) {
        statusEl.textContent = 'No private conversations yet. Type a username to start one.';
        statusEl.hidden = false;
        return;
    }

    statusEl.hidden = true;

    filteredItems.forEach((item, idx) => {
        const li = document.createElement('li');
        li.className = 'channel-item' + (idx === selectedIndex ? ' selected' : '');
        li.setAttribute('role', 'option');
        li.setAttribute('aria-selected', idx === selectedIndex ? 'true' : 'false');

        const isCurrent = currentPeerName && item.peer.toLowerCase() === currentPeerName.toLowerCase();
        const badge = isCurrent ? '<span class="channel-current-badge">current</span>' : '';
        const newTag = item.isNew ? '<span class="channel-new-badge">new</span>' : '';
        const clearBtnHtml = !item.isNew
            ? `<button type="button" class="channels-close-btn dm-delete-btn" title="Delete history with @${utils.escapeHTML(item.peer)}" aria-label="Delete DM history">✕</button>`
            : '';

        li.innerHTML = `
            <span class="channel-item-name">@${utils.escapeHTML(item.peer)}${badge}${newTag}</span>
            <span class="channel-item-meta">${utils.escapeHTML(item.detail)} ${clearBtnHtml}</span>
        `;

        li.addEventListener('mouseenter', () => {
            selectedIndex = idx;
            updateSelection();
        });

        li.addEventListener('click', (e) => {
            const deleteBtn = e.target && typeof e.target.closest === 'function'
                ? e.target.closest('.dm-delete-btn')
                : (e.target && e.target.classList && e.target.classList.contains('dm-delete-btn') ? e.target : null);
            if (deleteBtn) {
                e.stopPropagation();
                e.preventDefault();
                showDeleteConfirm(item.peer);
                return;
            }
            selectItem(item);
        });

        listEl.appendChild(li);
    });
}

async function loadDms() {
    const token = ++fetchToken;
    if (statusEl) {
        statusEl.textContent = 'Loading private conversations...';
        statusEl.hidden = false;
    }
    if (listEl) {
        listEl.innerHTML = '';
    }

    try {
        const data = await api.dms();
        if (token !== fetchToken) return;
        allDms = parseDmsResult(data && data.result ? data.result : '');
        selectedIndex = 0;
        renderList();
    } catch (err) {
        if (token !== fetchToken) return;
        console.error('Failed to load DMs:', err);
        allDms = [];
        filteredItems = [];
        if (statusEl) {
            statusEl.textContent = 'Failed to load private conversations.';
            statusEl.hidden = false;
        }
    }
}

function handleKeyDown(e) {
    if (!isOpen()) return;
    if (pendingDeletePeer) {
        if (e.key === 'Escape') {
            e.preventDefault();
            hideDeleteConfirm({ restoreFocus: true });
        } else if (
            e.key === 'ArrowDown' ||
            e.key === 'ArrowUp' ||
            (e.ctrlKey && (e.key.toLowerCase() === 'n' || e.key.toLowerCase() === 'p'))
        ) {
            e.preventDefault();
        } else if (e.key === 'Enter') {
            if (document.activeElement !== confirmCancelBtn && document.activeElement !== confirmDeleteBtn) {
                e.preventDefault();
            }
        }
        return;
    }
    if (e.key === 'Escape') {
        e.preventDefault();
        closeModal();
    } else if (e.key === 'ArrowDown' || (e.ctrlKey && e.key.toLowerCase() === 'n')) {
        e.preventDefault();
        if (filteredItems.length > 0) {
            selectedIndex = (selectedIndex + 1) % filteredItems.length;
            updateSelection();
        }
    } else if (e.key === 'ArrowUp' || (e.ctrlKey && e.key.toLowerCase() === 'p')) {
        e.preventDefault();
        if (filteredItems.length > 0) {
            selectedIndex = (selectedIndex - 1 + filteredItems.length) % filteredItems.length;
            updateSelection();
        }
    } else if (e.key === 'Enter') {
        if (filteredItems.length > 0 && selectedIndex >= 0 && selectedIndex < filteredItems.length) {
            e.preventDefault();
            selectItem(filteredItems[selectedIndex]);
        }
    }
}

function ensureOverlay() {
    if (overlay) return overlay;

    overlay = document.createElement('div');
    overlay.id = 'dms-modal-overlay';
    overlay.className = 'channels-overlay';
    overlay.setAttribute('role', 'dialog');
    overlay.setAttribute('aria-modal', 'true');
    overlay.setAttribute('aria-label', 'Private conversations');
    overlay.hidden = true;

    overlay.innerHTML = `
        <div class="channels-modal">
            <div class="channels-header">
                <h3>Private Messages</h3>
                <div class="channels-header-actions">
                    <button type="button" class="channels-switch-btn" aria-label="Switch to channels" hidden># Channels</button>
                    <button type="button" class="channels-close-btn" aria-label="Close private messages">✕</button>
                </div>
            </div>
            <div class="channels-controls">
                <input type="text" class="channels-filter" placeholder="Filter or type @username..." autocomplete="off">
            </div>
            <div class="dm-confirm-panel" role="alertdialog" aria-live="assertive" aria-label="Confirm delete conversation" hidden>
                <div class="dm-confirm-text"></div>
                <div class="dm-confirm-actions">
                    <button type="button" class="dm-confirm-cancel-btn">Cancel</button>
                    <button type="button" class="dm-confirm-delete-btn">Delete</button>
                </div>
            </div>
            <div class="channels-status" hidden></div>
            <ul class="channels-list" role="listbox" aria-label="Private conversations"></ul>
            <div class="channels-hint">↑↓ navigate · Enter open DM · ✕ delete history · Esc close</div>
        </div>
    `;

    filterInput = overlay.querySelector('.channels-filter');
    listEl = overlay.querySelector('.channels-list');
    statusEl = overlay.querySelector('.channels-status');
    switchBtn = overlay.querySelector('.channels-switch-btn');
    confirmPanel = overlay.querySelector('.dm-confirm-panel');
    confirmTextEl = overlay.querySelector('.dm-confirm-text');
    confirmCancelBtn = overlay.querySelector('.dm-confirm-cancel-btn');
    confirmDeleteBtn = overlay.querySelector('.dm-confirm-delete-btn');
    const closeBtn = overlay.querySelector('.channels-close-btn');

    switchBtn.addEventListener('click', (e) => {
        e.stopPropagation();
        e.preventDefault();
        const cb = onSwitchToChannelsCallback;
        closeModal();
        if (typeof cb === 'function') {
            cb();
        }
    });
    closeBtn.addEventListener('click', closeModal);
    confirmCancelBtn.addEventListener('click', (e) => {
        e.stopPropagation();
        e.preventDefault();
        hideDeleteConfirm({ restoreFocus: true });
    });
    confirmDeleteBtn.addEventListener('click', (e) => {
        e.stopPropagation();
        e.preventDefault();
        const peer = pendingDeletePeer;
        hideDeleteConfirm({ restoreFocus: true });
        if (peer && typeof onClearCallback === 'function') {
            Promise.resolve(onClearCallback(peer)).then(() => loadDms());
        }
    });
    overlay.addEventListener('pointerdown', (e) => {
        backdropPointerDown = (e.target === overlay);
    });
    overlay.addEventListener('click', (e) => {
        if (e.target === overlay && backdropPointerDown && (Date.now() - openedAt) > 150) {
            closeModal();
        }
        backdropPointerDown = false;
    });

    filterInput.addEventListener('input', () => {
        if (pendingDeletePeer) {
            hideDeleteConfirm();
        }
        selectedIndex = 0;
        renderList();
    });

    document.body.appendChild(overlay);
    return overlay;
}

function openModal({ currentPeer = '', onSelect = null, onClear = null, onSwitchToChannels = null } = {}) {
    ensureOverlay();
    previouslyFocused = document.activeElement;
    currentPeerName = (currentPeer || '').replace(/^@/, '');
    onSelectCallback = onSelect;
    onClearCallback = onClear;
    onSwitchToChannelsCallback = onSwitchToChannels;
    if (switchBtn) {
        switchBtn.hidden = typeof onSwitchToChannels !== 'function';
    }
    allDms = [];
    filteredItems = [];
    selectedIndex = 0;
    hideDeleteConfirm();
    backdropPointerDown = false;
    openedAt = Date.now();

    filterInput.value = '';
    overlay.hidden = false;
    // Defer keydown binding so the Enter key that submitted /dms finishes bubbling first
    setTimeout(() => {
        if (isOpen()) {
            document.addEventListener('keydown', handleKeyDown);
        }
    }, 0);
    filterInput.focus();

    return loadDms();
}

export default {
    openModal,
    closeModal,
    isOpen,
    parseDmsResult
};
