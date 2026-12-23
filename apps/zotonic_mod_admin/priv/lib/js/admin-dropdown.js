/* Keep admin dropdowns within the visual viewport without changing Bootstrap's
 * click/keyboard behaviour. Only the menu scrolls, not the page underneath it. */
(function($) {
    'use strict';
    const open = new Map();
    let frame;

    function clear(menu) {
        menu.classList.remove('admin-dropdown-scroll');
        menu.style.removeProperty('--admin-dropdown-height');
        menu.style.removeProperty('--admin-dropdown-shift');
    }

    function fit(menu, toggle) {
        const scroll = menu.scrollTop;
        clear(menu);
        if (!menu.isConnected || !menu.getClientRects().length) return;
        const viewport = window.visualViewport;
        const top = (viewport?.offsetTop || 0) + 8;
        const bottom = (viewport?.offsetTop || 0) + (viewport?.height || window.innerHeight) - 8;
        const rect = menu.getBoundingClientRect();
        if (rect.top >= top && rect.bottom <= bottom) return;

        const anchor = toggle.getBoundingClientRect();
        const below = Math.max(0, bottom - Math.max(top, anchor.bottom + 2));
        const above = Math.max(0, Math.min(bottom, anchor.top - 2) - top);
        const upwards = above > below;
        // Static menus in a collapsed navbar must remain in the document flow.
        const isStatic = getComputedStyle(menu).position === 'static';
        const available = isStatic ? Math.max(0, bottom - Math.max(top, rect.top))
            : Math.max(above, below);
        menu.style.setProperty('--admin-dropdown-height', Math.floor(available) + 'px');
        menu.classList.add('admin-dropdown-scroll');
        if (!isStatic) {
            const limited = menu.getBoundingClientRect();
            const desired = upwards ? anchor.top - 2 - limited.height : anchor.bottom + 2;
            const position = Math.max(top, Math.min(desired, bottom - limited.height));
            menu.style.setProperty('--admin-dropdown-shift', (position - limited.top) + 'px');
        }
        menu.scrollTop = scroll;
    }

    function schedule() {
        if (frame || !open.size) return;
        frame = requestAnimationFrame(() => {
            frame = undefined;
            open.forEach((toggle, menu) => {
                if (!menu.isConnected || !toggle.isConnected) open.delete(menu);
                else fit(menu, toggle);
            });
        });
    }

    $(document).on('shown.bs.dropdown', function(event) {
        const toggle = event.relatedTarget;
        const menu = event.target.querySelector(':scope > .dropdown-menu');
        if (!menu || !toggle) return;
        menu.scrollTop = 0;
        open.set(menu, toggle);
        fit(menu, toggle);
    }).on('hidden.bs.dropdown', function(event) {
        const menu = event.target.querySelector(':scope > .dropdown-menu');
        if (menu) { open.delete(menu); clear(menu); }
    });
    document.addEventListener('focusin', event => {
        const menu = event.target.closest('.admin-dropdown-scroll');
        if (!menu) return;
        const bounds = menu.getBoundingClientRect();
        const item = event.target.getBoundingClientRect();
        if (item.top < bounds.top) menu.scrollTop -= bounds.top - item.top;
        else if (item.bottom > bounds.bottom) menu.scrollTop += item.bottom - bounds.bottom;
    });
    // Type to jump: in an open role="menu" dropdown, typing (the start of) a label
    // focuses the matching item. Repeating one letter steps through its matches.
    let typed = '';
    let typedAt = 0;

    function normalize(text) {
        return text.normalize('NFD').replace(/[\u0300-\u036f]/g, '')
            .replace(/\s+/g, ' ').trim().toLowerCase();
    }

    document.addEventListener('keydown', event => {
        if (event.key.length !== 1 || event.ctrlKey || event.altKey || event.metaKey
            || event.isComposing || event.target.closest('input, textarea, select, [contenteditable]')) return;
        const menu = event.target.closest('.open')?.querySelector(':scope > .dropdown-menu[role="menu"]');
        if (!menu) return;
        if (event.timeStamp - typedAt > 800) typed = '';
        // A space only counts within a label, otherwise Bootstrap handles it.
        if (event.key === ' ' && !typed) return;
        event.preventDefault();
        event.stopPropagation();
        typed += event.key;
        typedAt = event.timeStamp;

        const letters = normalize(typed);
        const isRepeat = [...letters].every(letter => letter === letters[0]);
        const search = isRepeat ? letters[0] : letters;
        const items = [...menu.querySelectorAll('li:not(.disabled) > a')]
            .filter(item => item.getClientRects().length);
        const current = items.indexOf(document.activeElement);
        const start = isRepeat ? current + 1 : Math.max(current, 0);
        items.slice(start).concat(items.slice(0, start))
            .find(item => normalize(item.textContent).startsWith(search))?.focus();
    }, true);
    window.addEventListener('resize', schedule);
    document.addEventListener('scroll', event => {
        // Scrolling inside the menu must not reset its geometry or scroll position.
        if (!(event.target instanceof Element) || !event.target.closest('.dropdown-menu')) schedule();
    }, true);
    window.visualViewport?.addEventListener('resize', schedule);
    window.visualViewport?.addEventListener('scroll', schedule);
})(jQuery);
