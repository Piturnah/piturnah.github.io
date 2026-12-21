// Shows what I'm listening to, from pitapi's `/scrobble-current/{user_id}` endpoint.
// Expects elements with IDs `currently-listening` (text) and `playing-vinyl` (cover art).

function get_currently_listening() {
    const url = "https://api.piturnah.xyz/scrobble-current/pit";
    fetch(url)
        .then((response) => {
            if (!response.ok) {
                throw new Error(`HTTP ${response.status}`);
            }
            return response.json();
        })
        .then((track) => {
            // `null` means nothing has been recorded for this user; leave the page as it is.
            if (track === null) {
                return;
            }
            const field = document.getElementById("currently-listening");

            // Built with DOM nodes rather than `innerHTML`, so names are always shown as text.
            const link = document.createElement("a");
            link.href = track.url;
            link.textContent = track.track;

            if (track.now_playing) {
                field.replaceChildren("I'm currently listening to ", link, `, by ${track.artist}.`);
                const vinyl = document.getElementById("playing-vinyl");
                if (track.image) {
                    vinyl.style.backgroundImage = `url("${track.image}")`;
                    vinyl.addEventListener("click", () => (window.location.href = track.url));
                    vinyl.style.display = "block";
                } else {
                    // No cover art, so hide the vinyl rather than show an empty or default one.
                    vinyl.style.display = "none";
                }
            } else {
                const ago = timeSince(new Date(track.listened_at * 1000));
                field.replaceChildren(
                    "The last track I listened to was ",
                    link,
                    ` by ${track.artist}, ${ago} ago.`,
                );
            }
        })
        .catch((err) => console.error("Could not load currently listening:", err));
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

get_currently_listening();
