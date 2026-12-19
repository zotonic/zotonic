/* Copyright 2026 Marc Worrell. Licensed under the Apache License, Version 2.0. */
(function () {
    "use strict";

    const form = document.querySelector("#rscform[data-edit-view]");
    if (!form) return;

    const container = form.closest(".admin-container");
    const content = form.querySelector("#poststuff");
    const masthead = container.querySelector(".edit-masthead");
    const publishing = form.querySelector(".edit-publishing");
    const status = publishing.querySelector(".edit-status");
    const accessSummary = publishing.querySelector("[data-access-summary]");
    const accessPanel = publishing.querySelector("#edit-access");
    const dates = content.querySelector(".edit-dates");
    const jump = publishing.querySelector(".edit-date-jump");
    const dateSummary = dates?.querySelector("[data-date-summary]");
    const readOnlyRange = dateSummary?.textContent.trim();
    const targets = form.querySelectorAll("[data-edit-target]");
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

    function updateHeader() {
        const y = form.dataset.editView === "content" ? content.scrollTop : 0;
        const offset = Math.min(masthead.offsetHeight, y / 2);
        masthead.style.setProperty("--edit-scroll", offset + "px");
        masthead.inert = offset > 0 && offset === masthead.offsetHeight;
        publishing.classList.toggle("is-compact", y > 100);
        if (y <= 100) status.setAttribute("aria-expanded", "false");
    }

    // Only change layout. Editors, live connections and module fields stay mounted.
    function showView(view) {
        form.dataset.editView = view;
        targets.forEach(button => button.setAttribute("aria-pressed", String(button.dataset.editTarget === view)));
        showPanel();
        updateHeader();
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
        return publishing.querySelectorAll("#sidebar-pub-period .row .date")[end ? 1 : 0]?.textContent.trim() || "";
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
        status.textContent = [
            field("is_published").checked ? status.dataset.published : status.dataset.draft,
            field("is_featured").checked && status.dataset.featured,
            access, period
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
            status.setAttribute("aria-expanded", "true");
            showPanel(panel.id);
        }
        for (let parent = field.parentElement; parent && parent !== form; parent = parent.parentElement) {
            if (parent.matches("details")) parent.open = true;
        }
    }

    targets.forEach(button => button.addEventListener("click", () => showView(button.dataset.editTarget)));
    panels.forEach(button => button.addEventListener("click", () => {
        showPanel(button.getAttribute("aria-expanded") === "true" ? null : button.getAttribute("aria-controls"));
    }));
    status.addEventListener("click", () => {
        showPanel();
        status.setAttribute("aria-expanded", String(status.getAttribute("aria-expanded") !== "true"));
    });
    function jumpTo(widget, focus) {
        showView("content");
        const tab = widget.closest(".tab-pane");
        if (tab) $(form).find('a[href="#' + CSS.escape(tab.id) + '"]').tab("show");
        requestAnimationFrame(() => {
            widget.scrollIntoView({ block: "start" });
            focus?.focus({ preventScroll: true });
        });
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
    const timezoneJump = dates?.querySelector("[data-timezone-jump]");
    const timezone = publishing.querySelector("#rsc-tz");
    document.addEventListener("click", event => {
        if (timezone && timezoneJump?.contains(event.target)) {
            reveal(timezone);
            // The optional time zone widget can be collapsed independently of the panel.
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
    const toolbar = form.querySelector(".edit-toolbar");
    new ResizeObserver(() => {
        form.style.setProperty("--toolbar-height", toolbar.offsetHeight + "px");
    }).observe(toolbar);
    new ResizeObserver(updateHeader).observe(masthead);
    updateSummary();
    form.classList.add("edit-ready");
})();
