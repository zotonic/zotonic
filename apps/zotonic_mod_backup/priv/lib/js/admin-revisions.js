(function () {
    "use strict";
    const root = document.querySelector(".admin-revisions");
    const diff = root?.querySelector("#page-diff");
    if (!diff) return;
    const panel = diff.firstElementChild;
    const picker = root.querySelector(".revision-picker");
    const links = Array.from(root.querySelectorAll("nav a"));
    let seq = 0;
    let fallback;
    let restoreFocus;

    function showRevision(href) {
        const url = new URL(href, location.href);
        const revision = url.searchParams.get("revision");
        const view = url.searchParams.get("view") || "";
        // Only rewrite the timeline URLs when switching between Changes and Saved page.
        if (view && view !== new URL(location.href).searchParams.get("view")) {
            links.forEach((link, index) => {
                const target = new URL(link.href);
                target.searchParams.set("view", view);
                link.href = target.href;
                picker.options[index].value = target.href;
            });
        }
        const index = links.findIndex(link => link.dataset.revision === revision);
        root.querySelector("nav [aria-current]")?.removeAttribute("aria-current");
        links[index]?.setAttribute("aria-current", "page");
        picker.selectedIndex = index;
        history.replaceState(history.state, "", url);
        restoreFocus = panel.contains(document.activeElement)
            ? (document.activeElement.matches("select") ? "select" : ".revision-modes [aria-current]")
            : null;
        panel.id = "revision-panel-" + (++seq);
        panel.inert = true;
        diff.setAttribute("aria-busy", "true");
        clearTimeout(fallback);
        // Recover via the same URL if the postback connection is lost.
        fallback = setTimeout(() => location.replace(url), 15000);
        z_event("backup-revision", {
            seq: String(seq), revision, view, compare: url.searchParams.get("compare") || ""
        });
    }

    root.addEventListener("click", event => {
        const link = event.target.closest("nav a, .revision-modes a");
        if (!link || event.defaultPrevented || event.button !== 0 || event.metaKey ||
            event.ctrlKey || event.shiftKey || event.altKey || !window.z_event) return;
        event.preventDefault();
        showRevision(link.href);
    });
    root.addEventListener("change", event => {
        if (event.target.matches("[data-revision-url]")) showRevision(event.target.value);
    });
    new MutationObserver(() => {
        clearTimeout(fallback);
        highlightDiff();
        diff.scrollTop = 0;
        panel.inert = false;
        diff.removeAttribute("aria-busy");
        if (restoreFocus && document.activeElement === document.body) {
            panel.querySelector(restoreFocus)?.focus({ preventScroll: true });
        }
    }).observe(panel, { childList: true });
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

    // Historical HTML must remain text, including after a panel update.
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

    function highlightPair(pair) {
        const nodes = Array.from(pair.querySelectorAll(".revision-text"));
        const words = nodes.map(node => node.textContent.match(/[\p{L}\p{M}\p{N}]+|\s+|[^\s]/gu) || []);
        const marks = changes(words[0], words[1]);
        nodes.forEach((node, i) => highlight(node, words[i], marks[i], i ? "ins" : "del"));
    }

    function highlightDiff() {
        panel.querySelectorAll("[data-word-diff]").forEach(highlightPair);
    }
    highlightDiff();
})();
