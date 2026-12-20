// Highlight text nodes only. Historical HTML must never become executable markup.
(function () {
    "use strict";
    const root = document.querySelector(".admin-revisions");
    if (!root) return;

    root.querySelectorAll("[data-revision-url]").forEach(select => {
        select.addEventListener("change", () => window.location.assign(select.value));
    });
    const active = root.querySelector("nav [aria-current]");
    if (active) {
        const nav = active.parentElement;
        nav.scrollTop = active.getBoundingClientRect().top - nav.getBoundingClientRect().top - nav.clientHeight / 3;
    }

    // Trim identical ends first, then align words within a bounded window.
    // Large rewrites highlight the middle as a whole instead of allocating
    // a quadratic table for an entire article.
    function changes(a, b) {
        let start = 0, endA = a.length, endB = b.length;
        while (start < endA && a[start] === b[start]) start++;
        while (endA > start && endB > start && a[endA - 1] === b[endB - 1]) {
            endA--;
            endB--;
        }
        const removed = new Set(), added = new Set();
        const width = endB - start + 1, size = width * (endA - start + 1);
        let i = start, j = start;
        if (size <= 250000 && i < endA && j < endB) {
            const table = new Uint32Array(size);
            const at = (x, y) => (x - start) * width + y - start;
            for (let x = endA - 1; x >= start; x--) {
                for (let y = endB - 1; y >= start; y--) {
                    table[at(x, y)] = a[x] === b[y] ? 1 + table[at(x + 1, y + 1)]
                        : Math.max(table[at(x + 1, y)], table[at(x, y + 1)]);
                }
            }
            while (i < endA && j < endB) {
                if (a[i] === b[j]) { i++; j++; }
                else if (table[at(i + 1, j)] >= table[at(i, j + 1)]) removed.add(i++);
                else added.add(j++);
            }
        }
        while (i < endA) removed.add(i++);
        while (j < endB) added.add(j++);
        return [removed, added];
    }

    function highlight(node, words, changed, tag) {
        const fragment = document.createDocumentFragment();
        for (let i = 0; i < words.length;) {
            const marked = changed.has(i);
            let end = i + 1;
            while (end < words.length && changed.has(end) === marked) end++;
            const part = marked ? document.createElement(tag) : document.createTextNode("");
            part.textContent = words.slice(i, end).join("");
            fragment.append(part);
            i = end;
        }
        node.replaceChildren(fragment);
    }

    root.querySelectorAll("[data-word-diff]").forEach(pair => {
        const nodes = Array.from(pair.querySelectorAll(".revision-text"));
        const words = nodes.map(node => node.textContent.match(/[\p{L}\p{M}\p{N}]+|\s+|[^\s]/gu) || []);
        const marks = changes(words[0], words[1]);
        nodes.forEach((node, i) => highlight(node, words[i], marks[i], i ? "ins" : "del"));
    });
})();
