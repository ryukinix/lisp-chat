import utils from './utils.js';
import notifications from './notifications.js';

let userClickCallback = null;
let clickListenerAttached = false;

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
    userList.addEventListener("click", async (e) => {
        const copyBtn = e.target && e.target.closest ? e.target.closest(".user-dm-copy-btn") : null;
        if (copyBtn) {
            e.stopPropagation();
            const item = copyBtn.closest(".user-item");
            const username = item && item.dataset.username;
            if (!username) return;
            const dmLink = buildDmLink(username);
            const copied = await copyText(dmLink);
            if (copied) {
                copyBtn.textContent = "✓";
                copyBtn.classList.add("copied");
                notifications.showNotification(`Copied DM link for @${username}: ${dmLink}`);
                setTimeout(() => {
                    copyBtn.textContent = "🔗";
                    copyBtn.classList.remove("copied");
                }, 1500);
            } else {
                notifications.showNotification(`DM link for @${username}: ${dmLink}`);
            }
            return;
        }
        const item = e.target && e.target.closest ? e.target.closest(".user-item") : null;
        if (!item || !item.dataset.username) return;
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
        li.style.color = utils.getUserColor(user);
        if (window.isLightTheme) {
            li.style.filter = "brightness(0.45) saturate(2)";
        } else {
            li.style.filter = "";
        }

        const nameSpan = document.createElement("span");
        nameSpan.className = "user-item-name";
        nameSpan.textContent = displayName;

        const copyBtn = document.createElement("button");
        copyBtn.type = "button";
        copyBtn.className = "user-dm-copy-btn";
        copyBtn.textContent = "🔗";
        copyBtn.title = `Copy DM link for @${user}`;
        copyBtn.setAttribute("aria-label", `Copy DM link for @${user}`);

        li.appendChild(nameSpan);
        li.appendChild(copyBtn);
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
        li.style.color = utils.getUserColor(user);
        li.style.filter = window.isLightTheme ? "brightness(0.45) saturate(2)" : "";
    });
}

export default { updateUserList, refreshUserListColors, initUserListClick };
