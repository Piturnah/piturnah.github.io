// Lets the header scroll away with the page, and brings it back on scrolling up.

const header = document.querySelector("header");
let offset = window.scrollY;
let prevOffset = offset;

window.addEventListener("scroll", () => {
    header.style.transform = offset > prevOffset ? `translate3d(0px, ${-window.scrollY}px, 0px)` : "";
    prevOffset = offset;
    offset = window.scrollY;
});
