// Shows what I'm listening to, from pitapi's `/scrobble-events/{user_id}` stream.
// Expects elements with IDs `currently-listening` (text) and `playing-vinyl` (cover art).
// pitapi sends the current track on connecting and again whenever it changes, holding a new
// track back until its cover is ready, so the page follows along without refreshing.

const EVENTS_URL = "https://api.piturnah.xyz/scrobble-events/pit";

// Seconds before reconnecting after the browser gives up on the stream, doubling up to the
// maximum on each failure in a row.
const RETRY_MIN = 5;
const RETRY_MAX = 60;
let retry = RETRY_MIN;

function listen_currently_listening() {
    const events = new EventSource(EVENTS_URL);
    events.onmessage = (event) => {
        retry = RETRY_MIN;
        show_track(JSON.parse(event.data));
    };
    events.onerror = () => {
        // The browser reconnects by itself after a dropped connection, but gives up for good
        // on an HTTP error, such as a 502 from Cloudflare while pitapi restarts.
        if (events.readyState === EventSource.CLOSED) {
            setTimeout(listen_currently_listening, retry * 1000);
            retry = Math.min(retry * 2, RETRY_MAX);
        }
    };
}

function show_track(track) {
    // `null` means nothing has been recorded for this user; leave the page as it is.
    if (track === null) {
        return;
    }
    const field = document.getElementById("currently-listening");
    const vinyl = document.getElementById("playing-vinyl");

    // Built with DOM nodes rather than `innerHTML`, so names are always shown as text.
    const link = document.createElement("a");
    link.href = track.url;
    link.textContent = track.track;

    if (track.now_playing) {
        field.replaceChildren("I'm currently listening to ", link, `, by ${track.artist}.`);
        if (track.image) {
            vinyl.style.backgroundImage = `url("${track.image}")`;
            // Assigned rather than added, so a later track replaces this one's link.
            vinyl.onclick = () => (window.location.href = track.url);
            vinyl.style.display = "block";
        } else {
            // No cover art, so hide the vinyl rather than show an empty or default one.
            vinyl.style.display = "none";
        }
    } else {
        // Nothing is playing any more, so the vinyl would be out of date.
        vinyl.style.display = "none";
        const ago = timeSince(new Date(track.listened_at * 1000));
        field.replaceChildren(
            "The last track I listened to was ",
            link,
            ` by ${track.artist}, ${ago} ago.`,
        );
    }
}

// Adapted from <https://stackoverflow.com/questions/3177836/how-to-format-time-since-xxx-e-g-4-minutes-ago-similar-to-stack-exchange-site>.
function timeSince(date) {
    const seconds = Math.floor((new Date() - date) / 1000);
    const units = [
        ["year", 31536000],
        ["month", 2592000],
        ["day", 86400],
        ["hour", 3600],
        ["minute", 60],
    ];
    for (const [name, length] of units) {
        const interval = seconds / length;
        if (interval > 1) {
            const count = Math.floor(interval);
            return `${count} ${name}${count === 1 ? "" : "s"}`;
        }
    }
    return `${seconds} seconds`;
}

listen_currently_listening();
