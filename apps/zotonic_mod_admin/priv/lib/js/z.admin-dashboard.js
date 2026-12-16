/* Copyright 2026 Zotonic. Apache-2.0. */
(function () {
    "use strict";

    const visibility = row => row.querySelector('[name="panel_id"]');
    const fields = row => Array.from(row.querySelectorAll("[data-inherited]"));
    const changed = field => field.dataset.inherited !==
        (field.type === "checkbox" ? String(Number(field.checked)) : field.value);
    const resetField = field => {
        if (field.type === "checkbox") field.checked = field.dataset.inherited === "1";
        else field.value = field.dataset.inherited;
    };

    function wireMoves(list, onMove) {
        const reducedMotion = window.matchMedia("(prefers-reduced-motion: reduce)");
        const duration = 160;

        $(list).sortable({
            axis: "y",
            handle: ".dashboard-grip",
            tolerance: "pointer",
            placeholder: "z-drag-drop-placeholder",
            forcePlaceholderSize: true,
            revert: reducedMotion.matches ? false : duration,
            update: () => { onMove(); }
        });
        list.addEventListener("click", event => {
            const button = event.target.closest("button[data-move]");
            if (!button) return;
            const row = button.closest("li");
            const up = button.dataset.move === "up";
            const other = up ? row.previousElementSibling : row.nextElementSibling;
            if (!other) return;

            // Move the real form controls, then animate both rows from their old positions.
            const moved = [row, other];
            const tops = moved.map(item => item.offsetTop);
            if (up) other.before(row);
            else other.after(row);
            onMove();
            button.focus({ preventScroll: true });
            if (!reducedMotion.matches) {
                moved.forEach((item, index) => {
                    const dy = tops[index] - item.offsetTop;
                    item.animate([
                        { transform: "translateY(" + dy + "px)" },
                        { transform: "translateY(0)" }
                    ], { duration, easing: "ease-out" });
                });
            }
        });
    }

    function wireQueryPicker(editor, list, prepareRow, onChange) {
        const picker = editor.querySelector("#dashboard-query-picker");
        const toggle = editor.querySelector("#dashboard-query-toggle");
        const search = picker.querySelector("input");
        const results = picker.querySelector("[data-results]");
        const findRow = key => Array.from(list.children).find(row => visibility(row).value === key);
        let seq = 0;
        let timer;
        const findQueries = delay => {
            clearTimeout(timer);
            const target = document.createElement("div");
            target.id = results.dataset.prefix + (++seq);
            target.textContent = results.dataset.loading;
            results.replaceChildren(target);
            timer = setTimeout(() => {
                if (picker.isConnected) z_event("dashboard-find-query", {seq: String(seq), text: search.value});
            }, delay);
        };
        const setPicker = open => {
            toggle.setAttribute("aria-expanded", String(open));
            picker.hidden = !open;
            if (open) {
                search.value = "";
                search.focus();
                findQueries(0);
            } else {
                clearTimeout(timer);
                results.replaceChildren();
                toggle.focus();
            }
        };
        toggle.addEventListener("click", () => setPicker(picker.hidden));
        picker.querySelector("[data-close]").addEventListener("click", () => setPicker(false));
        search.addEventListener("input", () => findQueries(220));
        search.addEventListener("keydown", event => {
            if (event.key === "Enter") {
                event.preventDefault();
                findQueries(0);
            }
            if (event.key === "Escape") {
                event.preventDefault();
                // Close only the picker, keeping unsaved changes in the dialog.
                event.stopPropagation();
                setPicker(false);
            }
        });

        // Include pending additions and visibility changes when updating the picker.
        const syncMatches = () => {
            results.querySelectorAll("[data-add-query]").forEach(button => {
                const row = findRow(button.dataset.addQuery);
                const added = row && visibility(row).checked;
                button.disabled = !!added;
                const text = added ? button.dataset.added : row ? button.dataset.show : button.dataset.add;
                if (button.textContent !== text) button.textContent = text;
            });
        };
        new MutationObserver(syncMatches).observe(results, { childList: true, subtree: true });

        results.addEventListener("click", event => {
            const add = event.target.closest("[data-add-query]");
            if (!add) return;
            let row = findRow(add.dataset.addQuery);
            if (!row) {
                row = add.closest(".dashboard-query-match").querySelector("template").content.firstElementChild.cloneNode(true);
                list.prepend(row);
                prepareRow(row);
                $(list).sortable("refresh");
            }
            visibility(row).checked = true;
            row.querySelector(".dashboard-options").hidden = false;
            const settings = row.querySelector("[data-settings]");
            settings.setAttribute("aria-expanded", "true");
            onChange(row);
            setPicker(false);
            settings.focus({ preventScroll: true });
            row.scrollIntoView({ block: "nearest" });
        });
        list.addEventListener("click", event => {
            const remove = event.target.closest("[data-remove-query]");
            if (!remove) return;
            remove.closest("li").remove();
            onChange();
            toggle.focus();
        });
        return syncMatches;
    }

    // A scope switch replaces the editor. Keep all draft state local to this instance.
    window.z_admin_dashboard = function (editor) {
        const list = editor.querySelector("#dashboard-panels");
        const scope = editor.querySelector("#dashboard-scope");
        let dirty = false;
        if (scope) {
            const original = scope.value;
            list.addEventListener("input", () => { dirty = true; });
            scope.addEventListener("change", event => {
                if (dirty && !window.confirm(scope.dataset.discard)) {
                    scope.value = original;
                    event.stopImmediatePropagation();
                    return;
                }
                list.closest("form").inert = true;
            }, true);
        }

        const rows = () => Array.from(list.children);
        const orderButton = editor.querySelector("#dashboard-reset-order");
        const resetButton = editor.querySelector("#dashboard-field-reset").content.firstElementChild;
        // Added panels follow inherited ones in their existing relative order.
        const rank = row => visibility(row).dataset.inherited === "1"
            ? Number(row.dataset.position) : Number.MAX_SAFE_INTEGER;
        const byPosition = (a, b) => rank(a) - rank(b);
        const refreshOrder = () => {
            const enabled = rows().filter(row => visibility(row).checked);
            orderButton.hidden = !enabled.some((row, i) => i && byPosition(enabled[i - 1], row) > 0);
        };

        // Reset controls locally. Save computes overrides against the live parent.
        const refresh = row => {
            row.querySelector("[data-visibility]").hidden = !changed(visibility(row));
            row.querySelector("[data-reset-panel]").hidden = !fields(row).some(changed);
            const limit = row.querySelector("[data-limit]");
            if (limit) limit.hidden = row.querySelector("[data-view]")?.value === "counter";
            row.querySelectorAll(".dashboard-field").forEach(group => {
                group.querySelector("button").hidden = !changed(group.querySelector("[data-inherited]"));
            });
        };
        const prepareRow = row => {
            row.querySelectorAll(".dashboard-field").forEach(group => {
                const field = group.querySelector("[data-inherited]");
                const value = field.dataset.inherited;
                const text = field.type === "checkbox"
                    ? (value === "1" ? list.dataset.on : list.dataset.off)
                    : Array.from(field.options).find(option => option.value === value)?.text ?? value;
                const button = resetButton.cloneNode(true);
                button.title = list.dataset.reset + " " + text;
                const label = group.querySelector("label span").textContent;
                button.setAttribute("aria-label", label + " · " + button.title);
                group.append(button);
                button.addEventListener("click", () => {
                    resetField(field);
                    dirty = true;
                    refresh(row);
                    field.focus();
                });
            });
            refresh(row);
        };

        function onChange(row) {
            dirty = true;
            if (row) refresh(row);
            refreshOrder();
            syncMatches();
        }

        rows().forEach(prepareRow);
        refreshOrder();
        const syncMatches = wireQueryPicker(editor, list, prepareRow, onChange);
        wireMoves(list, onChange);
        list.addEventListener("change", event => onChange(event.target.closest("li")));
        orderButton.addEventListener("click", () => {
            const ordered = rows().sort(byPosition);
            list.append(...ordered.filter(row => visibility(row).checked),
                        ...ordered.filter(row => !visibility(row).checked));
            onChange();
            visibility(list.firstElementChild).focus();
        });

        list.addEventListener("click", event => {
            const reset = event.target.closest("[data-reset-panel]");
            if (reset) {
                const panel = reset.closest("li");
                const show = visibility(panel);
                const restorePosition = !show.checked && changed(show);
                fields(panel).forEach(resetField);
                if (restorePosition) {
                    const next = rows().find(item => visibility(item).checked && byPosition(item, panel) > 0);
                    if (next) next.before(panel);
                }
                onChange(panel);
                show.focus();
                return;
            }
            const settings = event.target.closest("button[data-settings]");
            if (settings) {
                const options = settings.closest("li").querySelector(".dashboard-options");
                options.hidden = !options.hidden;
                settings.setAttribute("aria-expanded", String(!options.hidden));
                return;
            }
        });

        const selected = list.querySelector('button[data-settings][aria-expanded="true"]');
        if (selected) {
            requestAnimationFrame(() => {
                selected.focus({ preventScroll: true });
                selected.closest("li").scrollIntoView({ block: "center" });
            });
        }
    };
})();
