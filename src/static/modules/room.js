let activeRoom = null; // null | { type: 'channel', name: string } | { type: 'dm', peer: string }
const listeners = new Set();

function notifyListeners() {
    for (const listener of listeners) {
        try {
            listener(activeRoom);
        } catch (err) {
            console.error("Room listener error:", err);
        }
    }
}

function getExplicitUrlDmPeer() {
    const params = new URLSearchParams(window.location.search);
    const dm = params.get('dm');
    return dm ? dm.replace(/^@/, '').trim() : '';
}

function getExplicitUrlChannel() {
    let channel = window.location.search.substring(1).split('&')[0];
    if (!channel || channel.includes('=')) {
        return '';
    }
    try {
        channel = decodeURIComponent(channel);
    } catch (e) {
        /* keep raw */
    }
    return channel.replace(/^#/, '').trim();
}

function getCurrentDmPeer() {
    if (activeRoom) {
        return activeRoom.type === 'dm' ? activeRoom.peer : '';
    }
    return getExplicitUrlDmPeer();
}

function getCurrentChannelName() {
    if (activeRoom) {
        return activeRoom.type === 'channel' ? activeRoom.name : '';
    }
    if (getExplicitUrlDmPeer()) {
        return '';
    }
    return getExplicitUrlChannel();
}

function setActiveChannel(channelName) {
    const cleaned = (channelName || '').replace(/^#/, '').trim();
    if (!cleaned) return;
    if (activeRoom && activeRoom.type === 'channel' && activeRoom.name === cleaned) {
        return;
    }
    activeRoom = { type: 'channel', name: cleaned };
    notifyListeners();
}

function setActiveDm(peerName) {
    const cleaned = (peerName || '').replace(/^@/, '').trim();
    if (!cleaned) return;
    if (activeRoom && activeRoom.type === 'dm' && activeRoom.peer === cleaned) {
        return;
    }
    activeRoom = { type: 'dm', peer: cleaned };
    notifyListeners();
}

function resetActiveRoom() {
    if (activeRoom === null) return;
    activeRoom = null;
    notifyListeners();
}

function addListener(fn) {
    listeners.add(fn);
    return () => listeners.delete(fn);
}

export default {
    getExplicitUrlDmPeer,
    getExplicitUrlChannel,
    getCurrentDmPeer,
    getCurrentChannelName,
    setActiveChannel,
    setActiveDm,
    resetActiveRoom,
    addListener
};
