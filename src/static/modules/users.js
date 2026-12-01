import utils from './utils.js';
import notifications from './notifications.js';

let userClickCallback = null;
let clickListenerAttached = false;

const LONG_PRESS_MS = 500;
const MOVE_CANCEL_PX = 10;

function buildDmLink(username) {
    const cleanPath = window.location.pathname.replace(/\/index\.html$/, '/') || '/';
    const url = new URL(window.location.origin + cleanPath);
    url.search = `dm=${encodeURIComponent(username)}`;
    return url.toString();
}

async function copyText(text) {
    if (navigator.clipboard && typeof navigator.clipboard.writeText === 'function') {
        try {
            await navigator.clipboard.writeText(text);
            return true;
        } catch (e) {
            // Fall through to execCommand fallback
        }
    }
    try {
        const textarea = document.createElement('textarea');
        textarea.value = text;
        textarea.setAttribute('readonly', '');
        textarea.style.position = 'fixed';
        textarea.style.opacity = '0';
        document.body.appendChild(textarea);
        textarea.select();
        const ok = document.execCommand('copy');
        document.body.removeChild(textarea);
        return ok;
    } catch (e) {
        return false;
    }
}

function initUserListClick(callback) {
    userClickCallback = callback;
    const userList = document.getElementById("user-list");
    if (!userList || clickListenerAttached) return;
    clickListenerAttached = true;

    let pressTimer = null;
    let longPressTriggered = false;
    let startX = 0;
    let startY = 0;

    function cancelLongPress() {
        if (pressTimer !== null) {
            clearTimeout(pressTimer);
            pressTimer = null;
        }
    }

    userList.addEventListener("pointerdown", (e) => {
        if (e.button !== 0 && e.pointerType === "mouse") return;
        const item = e.target && e.target.closest ? e.target.closest(".user-item") : null;
        if (!item || !item.dataset.username) return;
        cancelLongPress();
        longPressTriggered = false;
        startX = e.clientX;
        startY = e.clientY;
        const username = item.dataset.username;

        pressTimer = setTimeout(async () => {
            pressTimer = null;
            longPressTriggered = true;
            const dmLink = buildDmLink(username);
            const copied = await copyText(dmLink);
            if (navigator.vibrate) {
                try { navigator.vibrate(30); } catch (err) { /* ignore */ }
            }
            if (copied) {
                notifications.showNotification(`Copied DM link for @${username}: ${dmLink}`);
            } else {
                notifications.showNotification(`DM link for @${username}: ${dmLink}`);
            }
        }, LONG_PRESS_MS);
    });

    userList.addEventListener("pointermove", (e) => {
        if (pressTimer === null) return;
        if (Math.abs(e.clientX - startX) > MOVE_CANCEL_PX || Math.abs(e.clientY - startY) > MOVE_CANCEL_PX) {
            cancelLongPress();
        }
    });

    userList.addEventListener("pointerup", cancelLongPress);
    userList.addEventListener("pointercancel", cancelLongPress);
    userList.addEventListener("pointerleave", cancelLongPress);

    userList.addEventListener("contextmenu", (e) => {
        if (longPressTriggered) {
            e.preventDefault();
        }
    });

    userList.addEventListener("click", (e) => {
        const item = e.target && e.target.closest ? e.target.closest(".user-item") : null;
        if (!item || !item.dataset.username) return;
        if (longPressTriggered) {
            e.preventDefault();
            longPressTriggered = false;
            return;
        }
        // Allow Ctrl/Cmd/Shift+click to open the DM link in a new tab natively
        if (e.ctrlKey || e.metaKey || e.shiftKey) {
            return;
        }
        e.preventDefault();
        if (typeof userClickCallback === "function") {
            userClickCallback(item.dataset.username);
        }
    });
}

function getSuperscript(num) {
    const map = {
        '0': '⁰', '1': '¹', '2': '²', '3': '³', '4': '⁴',
        '5': '⁵', '6': '⁶', '7': '⁷', '8': '⁸', '9': '⁹'
    };
    return String(num).split('').map(char => map[char] || char).join('');
}

function updateUserList(usersString) {
    const userList = document.getElementById("user-list");
    if (!userList) return;

    const users = usersString.replace("users: ", "").split(",").map(u => u.trim()).filter(u => u.length > 0);
    userList.innerHTML = "";

    const userCounts = {};
    const order = [];
    users.forEach(user => {
        if (!userCounts[user]) {
            userCounts[user] = 0;
            order.push(user);
        }
        userCounts[user]++;
    });

    order.forEach(user => {
        const count = userCounts[user];
        const displayName = count > 1 ? `${user}${getSuperscript(count)}` : user;
        const li = document.createElement("li");
        li.className = "user-item";
        li.dataset.username = user;
        li.title = `Open DM with @${user}`;
        const color = utils.getUserColor(user);
        li.style.color = color;
        if (window.isLightTheme) {
            li.style.filter = "brightness(0.45) saturate(2)";
        } else {
            li.style.filter = "";
        }

        const link = document.createElement("a");
        link.className = "user-item-link";
        link.href = `/?dm=${encodeURIComponent(user)}`;
        link.textContent = displayName;
        link.style.color = color;
        link.title = `Click to open DM with @${user} (hold to copy link)`;

        li.appendChild(link);
        userList.appendChild(li);
    });
}

// Re-render user list colors when theme changes
export function refreshUserListColors() {
    const userList = document.getElementById("user-list");
    if (!userList) return;
    const items = userList.querySelectorAll('.user-item');
    items.forEach(li => {
        const user = li.dataset.username;
        if (!user) return;
        const color = utils.getUserColor(user);
        li.style.color = color;
        li.style.filter = window.isLightTheme ? "brightness(0.45) saturate(2)" : "";
        const link = li.querySelector('.user-item-link');
        if (link) {
            link.style.color = color;
        }
    });
}

export default { updateUserList, refreshUserListColors, initUserListClick };
