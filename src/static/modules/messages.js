import config from './config.js';
import utils from './utils.js';
import formatting from './formatting.js';
import notifications from './notifications.js';
import users from './users.js';
import auth from './auth.js';
import network from './network.js';
import reply from './reply.js';
import push from './push.js';
import settings from './settings.js';
import room from './room.js';

const chat = document.getElementById("chat");

const messageCache = new Set();
const messageHistory = [];

let awaitingRoomLog = false;
let pendingRoomNotices = [];
let pendingRoomLogTimer = null;

function clearMessages() {
    chat.innerHTML = "";
    messageCache.clear();
    messageHistory.length = 0;
    awaitingRoomLog = false;
    pendingRoomNotices = [];
    if (pendingRoomLogTimer) {
        clearTimeout(pendingRoomLogTimer);
        pendingRoomLogTimer = null;
    }
}

function checkChatIsAtBottom() {
    const scrollThreshold = 100;
    return (chat.scrollHeight - chat.scrollTop - chat.clientHeight) <= scrollThreshold;
}

function processServerMessage(content, isRealTime) {
    const isJoin = content.includes("joined to the party");
    const isExit = content.includes("exited from the party");
    const isNickChange = content.includes("Your new nick is") || content.includes("Your new nick was normalized to");
    const isNickNormalized = content.includes("Your nickname was normalized to");
    const isSystemMessage = isJoin || isExit || isNickChange || isNickNormalized;
    const isUsersListResponse = content.startsWith("users: ");

    if (isNickNormalized) {
        const normMatch = content.match(/Your nickname was normalized to: @(\S+)/);
        if (normMatch && auth.getPendingLogin()) {
            auth.setUsername(normMatch[1].trim());
            auth.setPendingLogin(false);
            auth.updateUsernamePrefix();
            if (settings.get('pushNotifications')) {
                push.syncPushSubscription();
            }
        }
    }

    if (isNickChange) {
        const nickMatch = content.match(/Your new nick (?:is|was normalized to): @(\S+)/);
        if (nickMatch) {
            auth.setUsername(nickMatch[1].trim());
            auth.updateUsernamePrefix();
        }
    }

    if (isJoin) {
        const joinMatch = content.match(/The user @(\S+) joined to the party!(?:\s+(#\S+))?/);
        if (joinMatch) {
            if (isRealTime && joinMatch[2]) {
                room.setActiveChannel(joinMatch[2]);
            }
            if (auth.getPendingLogin()) {
                auth.setUsername(joinMatch[1].trim());
                auth.setPendingLogin(false);
                auth.updateUsernamePrefix();
                if (settings.get('pushNotifications')) {
                    push.syncPushSubscription();
                }
            }
        }
    }

    if (isRealTime) {
        const alreadyInMatch = content.match(/^You are already in (#\S+)$/);
        if (alreadyInMatch) {
            room.setActiveChannel(alreadyInMatch[1]);
        }
        const enteredDmMatch = content.match(/^Entered private conversation with @(\S+)/);
        if (enteredDmMatch) {
            room.setActiveDm(enteredDmMatch[1]);
        }
    }

    if (isSystemMessage) {
        network.requestUserList(true);
        if ((isJoin || isExit) && isRealTime) {
            notifications.showNotification(content);
        }
        if (isJoin || isExit) return false;
    } else if (isUsersListResponse) {
        users.updateUserList(content);
        if (network.getUserRequestsPending() > 0) {
            network.resetUserRequestsPending();
            return true;
        }
        return false;
    }
    return true;
}

function isMessageCached(line, from, doNotCache = false) {
    if (messageCache.has(line)) return true;

    if (!doNotCache && from != "@server") {
        messageCache.add(line);
        messageHistory.push(line);

        if (messageHistory.length > config.MAX_CACHE_SIZE) {
            const old = messageHistory.shift();
            messageCache.delete(old);
        }
    }
    return false;
}

function createMessageElement(date, timeHM, timeS, from, content) {
    const div = document.createElement("div");
    div.className = "message";
    div.dataset.date = date;
    div.dataset.timeHm = timeHM;
    div.dataset.timeS = timeS;
    div.dataset.from = from;
    if (from === "@server" || from === "@command") {
        div.dataset.system = "true";
    }

    const timeLink = document.createElement("a");
    timeLink.className = "timestamp";
    timeLink.innerHTML = `${timeHM}<span class="timestamp-seconds">:${timeS}</span>`;
    timeLink.style.cursor = "pointer";
    timeLink.style.textDecoration = "none";
    timeLink.style.color = "inherit";
    timeLink.title = "Click to reply / Right click to copy link";
    
    const channel = room.getCurrentChannelName() || "general";
    let refChannel = channel.replace('#', '');
    let refFrom = from;

    if (refFrom.startsWith("search:")) {
        refFrom = refFrom.substring(7);
    } else if (refFrom.startsWith("#") && refFrom.includes(":")) {
        const colonIndex = refFrom.indexOf(":");
        refChannel = refFrom.substring(1, colonIndex);
        refFrom = refFrom.substring(colonIndex + 1);
    }

    const reference = `<#${refChannel}: ${date} ${timeHM}:${timeS} [${refFrom}]>`;
    const cleanPath = window.location.pathname.replace(/\/index\.html$/, '/');
    const url = new URL(window.location.origin + cleanPath);
    url.search = `?${refChannel}&message_ref=${encodeURIComponent(reference)}`;
    timeLink.href = url.toString();

    timeLink.addEventListener("click", (e) => {
        e.preventDefault();
        const msgInput = document.getElementById("message-input");
        
        // Remove existing reference if any
        let currentText = msgInput.value.replace(/<[^>]+>\s*/g, '');
        msgInput.value = `${reference} ${currentText}`;
        msgInput.focus();
    });

    const fromSpan = document.createElement("span");
    fromSpan.textContent = `[${from}]: `;
    fromSpan.style.color = utils.getUserColor(from);

    const contentSpan = document.createElement("span");
    contentSpan.className = "msg-content";
    contentSpan.dataset.rawContent = content;
    contentSpan.innerHTML = formatting.formatMessage(content);

    div.appendChild(timeLink);
    div.appendChild(fromSpan);
    div.appendChild(contentSpan);

    return div;
}

function ensureDateDivider(el) {
    const date = el.dataset.date;
    if (!date) return;

    const getAdjacentMessage = (node, direction) => {
        let adj = direction === "prev" ? node.previousElementSibling : node.nextElementSibling;
        while (adj && !adj.classList.contains("message")) {
            adj = direction === "prev" ? adj.previousElementSibling : adj.nextElementSibling;
        }
        return adj;
    };

    const prevMsg = getAdjacentMessage(el, "prev");
    const nextMsg = getAdjacentMessage(el, "next");

    let node = el.previousElementSibling;
    while (node && node !== prevMsg && node.classList.contains("date-divider")) {
        let toRemove = node;
        node = node.previousElementSibling;
        toRemove.remove();
    }
    node = el.nextElementSibling;
    while (node && node !== nextMsg && node.classList.contains("date-divider")) {
        let toRemove = node;
        node = node.nextElementSibling;
        toRemove.remove();
    }

    const prevDate = prevMsg ? prevMsg.dataset.date : null;
    if (date !== prevDate) {
        const divider = document.createElement("div");
        divider.className = "date-divider";
        divider.dataset.date = date;
        divider.textContent = ` ${date} `;
        el.parentElement.insertBefore(divider, el);
    }

    if (nextMsg) {
        const nextDate = nextMsg.dataset.date;
        if (nextDate !== date) {
            const nextDivider = document.createElement("div");
            nextDivider.className = "date-divider";
            nextDivider.dataset.date = nextDate;
            nextDivider.textContent = ` ${nextDate} `;
            nextMsg.parentElement.insertBefore(nextDivider, nextMsg);
        }
    }
}

function insertMessageNode(div, anchor) {
    chat.insertBefore(div, anchor);
    ensureDateDivider(div);
}

function processStructuredMessage(line, match, anchor, prepend) {
    const [_, date, timeHM, timeS, from, content] = match;
    const effectiveDate = date || utils.getTodayDate();
    const normalizedLine = `|${effectiveDate} ${timeHM}:${timeS}| [${from}]: ${content}`;

    if (isMessageCached(normalizedLine, from, prepend)) return;

    if (from === "@server") {
        const shouldRender = processServerMessage(content, !date);
        if (!shouldRender) return;
    }

    const existingMsgs = chat.querySelectorAll(`.message[data-date="${effectiveDate}"][data-time-hm="${timeHM}"][data-time-s="${timeS}"][data-from="${from}"]`);
    for (const msg of existingMsgs) {
        const contentSpan = msg.querySelector(".msg-content");
        if (contentSpan) {
            const rawContent = contentSpan.dataset.rawContent;
            if (rawContent && rawContent.includes(content)) return;
            if (contentSpan.textContent.includes(content)) return;
        }
    }

    const lastMsg = anchor ? anchor.previousElementSibling : chat.lastElementChild;
    if (lastMsg && lastMsg.classList.contains("message") &&
        lastMsg.dataset.date === effectiveDate &&
        lastMsg.dataset.timeHm === timeHM &&
        lastMsg.dataset.timeS === timeS &&
        lastMsg.dataset.from === from) {

        const contentSpan = lastMsg.querySelector(".msg-content");
        if (contentSpan.dataset.rawContent !== undefined) {
            contentSpan.dataset.rawContent += "\\n" + content;
        }
        contentSpan.appendChild(document.createElement("br"));
        const newContent = document.createElement("span");
        newContent.innerHTML = formatting.formatMessage(content);
        while(newContent.firstChild) {
            contentSpan.appendChild(newContent.firstChild);
        }
        return;
    }

    const div = createMessageElement(effectiveDate, timeHM, timeS, from, content);

    insertMessageNode(div, anchor);

    // Check if this message is the one referenced in the URL
    const urlParams = new URLSearchParams(window.location.search);
    const messageRef = urlParams.get('message_ref');
    if (messageRef) {
        const refMatch = messageRef.match(/<(#?[A-zÀ-ú0-9_\-]+):\s*(\d{4}-\d{2}-\d{2})\s*(\d{2}:\d{2}):(\d{2})\s*\[(.*?)\]>/);
        if (refMatch) {
            const [_, refChannel, refDate, refTimeHM, refTimeS, refFrom] = refMatch;
            if (effectiveDate === refDate && timeHM === refTimeHM && timeS === refTimeS && from === refFrom) {
                div.classList.add('focused');
                setTimeout(() => div.scrollIntoView({ behavior: 'smooth', block: 'center' }), 100);
                
                // Remove focus on interaction
                const removeFocus = () => {
                    div.classList.remove('focused');
                    chat.removeEventListener('scroll', removeFocus);
                    chat.removeEventListener('click', removeFocus);
                    const msgInput = document.getElementById('message-input');
                    if (msgInput) {
                        msgInput.removeEventListener('input', removeFocus);
                        msgInput.removeEventListener('keydown', removeFocus);
                    }
                };

                // Add listeners after a short delay so the initial scroll doesn't trigger it
                setTimeout(() => {
                    chat.addEventListener('scroll', removeFocus, { once: true });
                    chat.addEventListener('click', removeFocus, { once: true });
                    const msgInput = document.getElementById('message-input');
                    if (msgInput) {
                        msgInput.addEventListener('input', removeFocus, { once: true });
                        msgInput.addEventListener('keydown', removeFocus, { once: true });
                    }
                }, 1000);

                // Clear message_ref from URL after first match to avoid re-triggering if new messages arrive
                const cleanPath = window.location.pathname.replace(/\/index\.html$/, '/');
                const newUrl = new URL(window.location.origin + cleanPath);
                let urlChannel = window.location.search.substring(1).split('&')[0];
                if (!urlChannel || urlChannel.includes('=')) {
                    urlChannel = refChannel.replace('#', '');
                }
                newUrl.search = `?${urlChannel}`;
                window.history.replaceState({}, '', newUrl);
            }
        }
    }
}

function addRawMessage(line, anchor) {
    const div = document.createElement("div");
    div.className = "message";
    div.dataset.date = utils.getTodayDate();
    
    const contentSpan = document.createElement("span");
    contentSpan.className = "msg-content";
    contentSpan.dataset.rawContent = line;
    contentSpan.innerHTML = formatting.formatMessage(line);
    
    div.appendChild(contentSpan);
    insertMessageNode(div, anchor);
}

function flushPendingRoomNotices() {
    awaitingRoomLog = false;
    if (pendingRoomLogTimer) {
        clearTimeout(pendingRoomLogTimer);
        pendingRoomLogTimer = null;
    }
    if (pendingRoomNotices.length === 0) return;
    const notices = pendingRoomNotices;
    pendingRoomNotices = [];
    for (const notice of notices) {
        addMessage(notice, false, false);
    }
}

function beginRoomSwitch() {
    awaitingRoomLog = true;
    pendingRoomNotices = [];
    if (pendingRoomLogTimer) {
        clearTimeout(pendingRoomLogTimer);
    }
    // Safety fallback if the room has no historical messages and /log returns empty
    pendingRoomLogTimer = setTimeout(() => {
        flushPendingRoomNotices();
    }, 350);
}

function isDeferrableRoomNotice(text) {
    const trimmed = text.trim();
    if (!trimmed || trimmed.includes('\n')) return false;
    // Real-time @server/@command notices have no YYYY-MM-DD date prefix
    const match = trimmed.match(/^\|(\d{2}:\d{2}):(\d{2})\| \[(@server|@command)\]: (.*)$/);
    if (!match) return false;
    const content = match[4];
    if (content.startsWith("users: ")) return false;
    return content.startsWith("Entered private conversation with ") ||
        content.includes("joined to the party") ||
        content.includes("exited from the party") ||
        content.startsWith("You are already in ");
}

function addMessage(text, prepend = false, forceNoScroll = false) {
    if (!prepend && awaitingRoomLog && isDeferrableRoomNotice(text)) {
        pendingRoomNotices.push(text);
        return;
    }

    const isUsersFrame = /^\|\d{2}:\d{2}:\d{2}\| \[@server\]: users: /.test(text.trim());
    const shouldFlushAfter = !prepend && awaitingRoomLog && !isUsersFrame;
    if (shouldFlushAfter) {
        awaitingRoomLog = false;
        if (pendingRoomLogTimer) {
            clearTimeout(pendingRoomLogTimer);
            pendingRoomLogTimer = null;
        }
    }

    const isAtBottom = checkChatIsAtBottom();
    const linesArray = text.split(/\r?\n/);
    let anchor = null;
    if (prepend) {
        anchor = chat.firstElementChild;
        while (anchor && !anchor.classList.contains("message")) {
            anchor = anchor.nextElementSibling;
        }
    }
    let previousScrollHeight = chat.scrollHeight;

    for (const line of linesArray) {
        if (!line.trim()) continue;
        if (auth.handleAuthHandshake(line)) continue;

        const match = line.match(/^\|(?:(\d{4}-\d{2}-\d{2}) )?(\d{2}:\d{2}):(\d{2})\| \[(.*?)\]: (.*)$/);
        if (match) {
            processStructuredMessage(line, match, anchor, prepend);
        } else {
            addRawMessage(line, anchor);
        }
    }

    if (shouldFlushAfter && pendingRoomNotices.length > 0) {
        flushPendingRoomNotices();
    }

    if (prepend && chat.scrollHeight > previousScrollHeight) {
        chat.scrollTop += chat.scrollHeight - previousScrollHeight;
    } else if (isAtBottom && !prepend && !forceNoScroll) {
        chat.scrollTop = chat.scrollHeight;
    }
    
    // Defer updating reference states so it doesn't block rendering
    setTimeout(() => {
        reply.updateReplyReferenceStates();
    }, 10);
}

function refreshMessageContent() {
    const msgs = chat.querySelectorAll('.message .msg-content');
    for (const span of msgs) {
        const raw = span.dataset.rawContent;
        if (!raw) continue;
        // Handle multi-line messages where rawContent uses literal \n (backslash + n)
        const lines = raw.split('\n');
        if (lines.length > 1) {
            span.innerHTML = lines.map(line => formatting.formatMessage(line)).join('<br>');
        } else {
            span.innerHTML = formatting.formatMessage(raw);
        }
    }
    // Re-apply reply reference states after re-render
    setTimeout(() => {
        if (reply.updateReplyReferenceStates) reply.updateReplyReferenceStates();
    }, 10);
}

export default { chat, clearMessages, beginRoomSwitch, checkChatIsAtBottom, addMessage, refreshMessageContent };