/* Copyright 2026 Marc Worrell. Licensed under the Apache License, Version 2.0. */
(function () {
    "use strict";

    const form = document.querySelector("#rscform[data-edit-view]");
    if (!form) return;

    const content = form.querySelector("#poststuff");
    const masthead = form.querySelector(".edit-masthead");
    const toolbar = form.querySelector(".edit-toolbar");
    const compact = form.querySelector(".edit-compact-title");
    const languages = content.querySelector("#translation-tabs");
    const basics = content.querySelector("#edit-basics");
    const publishing = form.querySelector(".edit-publishing");
    const status = publishing.querySelector(".edit-status");
    const accessSummary = publishing.querySelector("[data-access-summary]");
    const accessPanel = publishing.querySelector("#edit-access");
    const dates = content.querySelector(".edit-dates");
    const jump = publishing.querySelector(".edit-date-jump");
    const dateSummary = dates?.querySelector("[data-date-summary]");
    const readOnlyRange = dateSummary?.textContent.trim();
    const targets = form.querySelectorAll("[data-edit-target]");
    const shortcuts = form.querySelectorAll("[data-edit-shortcut]");
    const panels = publishing.querySelectorAll("[data-edit-panel]");
    const field = name => form.elements.namedItem(name);
    const dateFormat = new Intl.DateTimeFormat(document.documentElement.lang || undefined, {
        day: "numeric", month: "short", year: "numeric", timeZone: "UTC"
    });

    function showPanel(id) {
        panels.forEach(button => {
            const panel = document.getElementById(button.getAttribute("aria-controls"));
            const open = panel.id === id;
            button.setAttribute("aria-expanded", String(open));
            panel.hidden = !open;
        });
    }

    function activeTitle() {
        return basics?.querySelector(".tab-pane.active .field-title") || basics?.querySelector(".field-title");
    }

    function updateHeader() {
        const title = activeTitle();
        const edge = Math.max(content.getBoundingClientRect().top, toolbar.getBoundingClientRect().bottom,
            languages?.getBoundingClientRect().bottom || 0);
        const inContent = form.dataset.editView === "content";
        const visible = inContent && title?.getClientRects().length && title.getBoundingClientRect().bottom > edge;
        compact.hidden = !!visible;
        publishing.classList.toggle("is-compact", inContent && !visible);
    }

    function updateTitle() {
        const title = activeTitle();
        const text = (title ? title.value.trim() : compact.dataset.savedTitle) || compact.dataset.untitled;
        compact.textContent = text;
        compact.title = text;
        if (title?.matches("textarea") && title.clientWidth) {
            // Wrap long headlines without introducing a second editable field.
            title.style.height = "auto";
            title.style.height = title.scrollHeight + "px";
        }
        updateHeader();
    }

    // Desktop has its own content scroller. Narrow layouts use the page scrollbar.
    let pageOffset = 0;
    let contentOffset = 0;
    function pageScroll() {
        return getComputedStyle(content).overflowY !== "auto";
    }

    // Move the existing live note, keeping one wired edit button and subscription.
    const note = form.querySelector("#admin-rsc-note");
    const noteHome = note?.parentElement;
    const scrollers = {
        content: [content],
        tools: [form.querySelector("#tools")],
        connections: [form.querySelector("#connections"), form.querySelector("#referrers")]
    };
    function updateNote() {
        const text = note.querySelector("#edit-note-text");
        const toggle = note.querySelector(".edit-note-toggle");
        const inHeader = note.parentElement === noteHome;
        if (!text && inHeader) return;

        // Only collapse after scrolling past the strip's height. Wait for
        // the top before restoring it so resizing the scroller cannot oscillate.
        const threshold = inHeader ? 0 : note.offsetHeight;
        const scrolled = pageScroll()
            ? window.scrollY > threshold
            : scrollers[form.dataset.editView].some(el => el?.scrollTop > threshold);
        if (!text || scrolled) {
            if (!inHeader) {
                noteHome.prepend(note);
                updateHeader();
            }
            return;
        }
        if (inHeader) {
            toolbar.after(note);
            updateHeader();
        }
        if (toggle.getAttribute("aria-expanded") !== "true") {
            toggle.hidden = text.scrollWidth <= text.clientWidth && !text.textContent.includes("\n");
        }
    }

    // Only change layout. Editors, live connections and module fields stay mounted.
    function showView(view) {
        const previous = form.dataset.editView;
        // Opening the Connections view brings the closed connections column back.
        if (view === "connections") setConnectionsClosed(false);
        if (previous === "content" && view !== previous) {
            contentOffset = content.scrollTop;
            pageOffset = window.scrollY;
            if (pageScroll()) window.scrollTo(0, 0);
        }
        form.dataset.editView = view;
        updateShortcuts(view);
        targets.forEach(button => button.setAttribute("aria-pressed", String(button.dataset.editTarget === view)));
        showPanel();
        updateTitle();
        if (previous !== view && view === "content") {
            if (pageScroll()) window.scrollTo(0, pageOffset);
            else content.scrollTop = contentOffset;
            updateHeader();
        }
        if (note) updateNote();
        requestAnimationFrame(() => window.z_editor?.init());
    }

    function dateValue(name, end) {
        const key = (end ? "1:" : "0:") + name;
        const date = field("dt:ymd:" + key)?.valueAsDate;
        const time = field("dt:hi:" + key);
        return date ? [dateFormat.format(date), time && !time.disabled && time.value].filter(Boolean).join(" ") : "";
    }

    function publicationDate(name, end) {
        // Read-only editors render the dates as text instead of input controls.
        if (field("dt:ymd:" + (end ? "1:" : "0:") + name)) return dateValue(name, end);
        return publishing.querySelectorAll("#sidebar-pub-period .date-range-fields .date")[end ? 1 : 0]?.textContent.trim() || "";
    }

    function accessLabel() {
        const source = accessPanel.querySelector("[data-access-label]")
            || accessPanel.querySelector("select[name=visible_for], select[name=content_group_id]");
        return source?.selectedOptions?.[0]?.textContent.trim() || source?.dataset.accessLabel?.trim() || "";
    }

    function updateSummary() {
        const periodSummary = publishing.querySelector("[data-period-summary]");
        const from = publicationDate("publication_start", false);
        const until = publicationDate("publication_end", true);
        let period = "";
        if (from && until) period = from + " – " + until;
        else if (from) period = [periodSummary?.dataset.from, from].filter(Boolean).join(" ");
        else if (until) period = [periodSummary?.dataset.until, until].filter(Boolean).join(" ");
        const access = accessLabel();
        if (periodSummary) periodSummary.textContent = period || periodSummary.dataset.empty;
        accessSummary.textContent = access;
        const published = field("is_published").checked;
        status.classList.toggle("is-published", published);
        status.textContent = [
            published ? status.dataset.published : status.dataset.draft,
            field("is_featured").checked && status.dataset.featured
        ].filter(Boolean).join(" · ") + " ▾";

        if (!dates) return;
        const start = dateValue("date_start", false);
        const end = dateValue("date_end", true);
        let range = "";
        if (start && end) range = start === end ? start : start + " – " + end;
        else if (start) range = dateSummary.dataset.from + " " + start;
        else if (end) range = dateSummary.dataset.until + " " + end;
        if (range && field("date_is_all_day")?.checked) range += " · " + dateSummary.dataset.allDay;
        if (!field("dt:ymd:0:date_start")) range = readOnlyRange;
        const remarks = Array.from(dates.querySelectorAll('input[name^="date_remarks"]')).some(input => input.value.trim());
        dateSummary.textContent = range || (remarks ? dateSummary.dataset.remarks : dateSummary.dataset.empty);
        jump.textContent = [dates.querySelector("[data-date-label]").textContent, range].filter(Boolean).join(" · ");
        jump.hidden = !dates.hasAttribute("data-prominent");
    }

    // Each group lists fields to combine. The next group is a fallback if all are empty.
    content.querySelectorAll("[data-summary-fields]").forEach(hint => {
        const widget = hint.closest(".widget");
        const groups = hint.dataset.summaryFields.split("|").map(group => group.split(" "));
        function value(name) {
            const input = widget.querySelector(`[name="${name}"], .tab-pane.active [name^="${name}$"]`);
            if (!input?.value) return "";
            return (input.selectedOptions?.[0]?.textContent || input.value).trim();
        }
        function updateHint() {
            const flag = hint.dataset.flag && field(hint.dataset.flag)?.checked;
            let summary = "";
            for (const names of groups) {
                summary = names.map(value).filter(Boolean).join(", ");
                if (summary) break;
            }
            hint.textContent = [flag && hint.dataset.flagLabel, summary].filter(Boolean).join(" · ")
                || hint.dataset.empty;
        }
        widget.addEventListener("input", updateHint);
        widget.addEventListener("change", updateHint);
        // The layout script runs before the admin tab scripts load.
        const language = new MutationObserver(updateHint);
        widget.querySelectorAll(".tab-pane").forEach(pane => {
            language.observe(pane, { attributeFilter: ["class"] });
        });
        updateHint();
    });

    function reveal(field) {
        if (!field || !form.contains(field)) return;
        if (field.closest("#poststuff")) showView("content");
        if (field.closest("#tools")) showView("tools");
        if (field.closest("#connections, #referrers")) showView("connections");
        const panel = field.closest(".edit-popover");
        if (panel) {
            showPanel(panel.id);
        }
        for (let parent = field.parentElement; parent && parent !== form; parent = parent.parentElement) {
            if (parent.matches("details")) parent.open = true;
        }
    }

    // The X on the connections column closes it, also on the next pages, until the Connections view is opened.
    function setConnectionsClosed(closed) {
        if (closed) form.dataset.connectionsClosed = "1";
        else delete form.dataset.connectionsClosed;
        try {
            if (closed) localStorage.setItem("z-admin-edit-connections-closed", "1");
            else localStorage.removeItem("z-admin-edit-connections-closed");
        } catch (e) { }
    }
    try {
        if (localStorage.getItem("z-admin-edit-connections-closed")) form.dataset.connectionsClosed = "1";
    } catch (e) { }
    form.querySelector(".edit-connections-close")?.addEventListener("click", () => {
        setConnectionsClosed(true);
        toolbar.querySelector('[data-edit-target="connections"]')?.focus({ preventScroll: true });
    });

    targets.forEach(button => button.addEventListener("click", () => showView(button.dataset.editTarget)));
    function updateShortcuts(view) {
        shortcuts.forEach(button => {
            button.hidden = button.dataset.editShortcut === view;
        });
    }
    updateShortcuts(form.dataset.editView);
    shortcuts.forEach(button => button.addEventListener("click", () => {
        showView(button.dataset.editShortcut);
        toolbar.querySelector('[data-edit-target][aria-pressed="true"]')?.focus({ preventScroll: true });
    }));
    panels.forEach(button => button.addEventListener("click", () => {
        showPanel(button.getAttribute("aria-expanded") === "true" ? null : button.getAttribute("aria-controls"));
    }));
    compact.addEventListener("click", () => {
        showView("content");
        const tab = basics?.closest(".tab-pane");
        if (tab && !tab.classList.contains("active")) {
            $(form).find('a[href="#' + CSS.escape(tab.id) + '"]').tab("show");
        }
        requestAnimationFrame(() => {
            content.scrollTop = 0;
            if (pageScroll()) window.scrollTo(0, 0);
            updateTitle();
            activeTitle()?.focus({ preventScroll: true });
        });
    });

    function jumpTo(widget, focus) {
        reveal(widget);
        if (widget.classList.contains("do_adminwidget")) {
            $(widget).data("z-adminwidget")?.show(true);
        }
        const tab = widget.closest(".tab-pane");
        if (tab) $(form).find('a[href="#' + CSS.escape(tab.id) + '"]').tab("show");
        requestAnimationFrame(() => {
            widget.scrollIntoView({ block: "start" });
            focus?.focus({ preventScroll: true });
        });
    }

    // Header indicators can be replaced on save or by a live module update.
    // Only offer a shortcut when the corresponding Details widget is mounted.
    const header = masthead.querySelector("#edit_admin_header");
    function bindDetailsLinks() {
        header.querySelectorAll("[data-edit-details]").forEach(indicator => {
            const widget = document.getElementById(indicator.dataset.editDetails);
            if (!widget?.closest("#tools") || indicator.closest("button")) return;
            const button = document.createElement("button");
            button.type = "button";
            button.className = "btn btn-link edit-details-jump";
            button.setAttribute("aria-label", indicator.title);
            button.setAttribute("aria-controls", widget.id);
            button.addEventListener("click", () => jumpTo(widget, widget.querySelector(".widget-toggle")));
            indicator.before(button);
            button.append(indicator);
        });
    }
    if (header) {
        bindDetailsLinks();
        new MutationObserver(bindDetailsLinks).observe(header, { childList: true, subtree: true });
    }

    // Some predicates have dedicated content widgets with their own upload and sort wires.
    form.querySelectorAll("[data-edit-jump]").forEach(button => {
        const widget = document.getElementById(button.dataset.editJump);
        if (!content.contains(widget)) return;
        button.hidden = false;
        button.addEventListener("click", () => jumpTo(widget, widget.querySelector("button, a[href]")));
    });
    if (dates) jump.addEventListener("click", () => {
        dates.open = true;
        jumpTo(dates, dates.querySelector('input[type="date"]:enabled') || dates.querySelector("summary"));
    });
    const timezone = form.querySelector("#rsc-tz");
    const timezonePanel = publishing.querySelector("#edit-timezone");
    const timezoneToggle = publishing.querySelector("[data-timezone-jump]");
    function showTimezone(open) {
        if (timezonePanel) timezonePanel.hidden = !open;
        timezoneToggle?.setAttribute("aria-expanded", String(open));
    }
    showTimezone(false);
    document.addEventListener("click", event => {
        const timezoneJump = timezone && form.contains(event.target) && event.target.closest("[data-timezone-jump]");
        if (timezoneJump) {
            // The pen in the publication panel also closes the setting again.
            const open = timezoneJump !== timezoneToggle || timezonePanel?.hidden !== false;
            showTimezone(open);
            if (!open) return;
            reveal(timezone);
            // The time zone widget starts collapsed when it is the time zone of the user.
            $(timezone.closest(".widget")).data("z-adminwidget")?.show(true);
            timezone.focus({ preventScroll: true });
            timezone.scrollIntoView({ block: "center" });
        } else if (!publishing.contains(event.target)) {
            showPanel();
        }
    });
    document.addEventListener("keydown", event => {
        if (event.key !== "Escape") return;
        const button = publishing.querySelector('[data-edit-panel][aria-expanded="true"]');
        if (button) {
            showPanel();
            button.focus();
        }
    });
    // Reveal the outer panel before admin-validation opens nested widgets and tabs.
    document.addEventListener("z:validation-failed", event => {
        reveal(event.detail.fields.find(el => el.type !== "hidden"));
    }, true);
    form.addEventListener("invalid", event => reveal(event.target), true);
    form.addEventListener("change", updateSummary);
    content.addEventListener("scroll", updateHeader, { passive: true });
    window.addEventListener("scroll", updateHeader, { passive: true });
    const resize = new ResizeObserver(() => {
        form.style.setProperty("--masthead-height", masthead.offsetHeight + "px");
        form.style.setProperty("--toolbar-height", toolbar.offsetHeight + "px");
        form.style.setProperty("--tabs-height", (languages?.offsetHeight || 0) + "px");
        updateHeader();
    });
    [masthead, toolbar, languages].filter(Boolean).forEach(el => resize.observe(el));
    if (basics) {
        const observer = new MutationObserver(updateTitle);
        const width = new ResizeObserver(updateTitle);
        basics.querySelectorAll(".field-title").forEach(title => {
            // A live thumbnail can change the title width without resizing its parent.
            width.observe(title);
            title.addEventListener("input", updateTitle);
            title.addEventListener("change", updateTitle);
            title.addEventListener("keydown", event => {
                if (event.key === "Enter" && !event.isComposing) event.preventDefault();
            });
            title.addEventListener("paste", event => {
                if (event.defaultPrevented || title.readOnly || title.disabled) return;
                const text = event.clipboardData?.getData("text/plain");
                if (!text) return;
                const line = text.replace(/[\r\n\u2028\u2029]+/g, " ");
                if (line === text) return;

                event.preventDefault();
                // Native insertion keeps the paste in the browser's undo history.
                if (!document.execCommand("insertText", false, line)) {
                    title.setRangeText(line, title.selectionStart, title.selectionEnd, "end");
                    title.dispatchEvent(new Event("input", { bubbles: true }));
                }
            });
        });
        basics.querySelectorAll(".tab-pane").forEach(pane => observer.observe(pane, { attributeFilter: ["class"] }));
        const outer = basics.closest(".tab-pane");
        if (outer) observer.observe(outer, { attributeFilter: ["class"] });
    }
    updateSummary();
    form.classList.add("edit-ready");
    if (note) {
        note.addEventListener("click", event => {
            const toggle = event.target.closest(".edit-note-toggle");
            if (toggle) {
                toggle.setAttribute("aria-expanded", toggle.getAttribute("aria-expanded") !== "true");
                updateNote();
            }
        });
        new MutationObserver(updateNote).observe(note, { childList: true, subtree: true });
        new ResizeObserver(updateNote).observe(form);
        for (const el of [...Object.values(scrollers).flat(), window]) {
            el?.addEventListener("scroll", updateNote, { passive: true });
        }
        updateNote();
    }
    updateTitle();
})();
