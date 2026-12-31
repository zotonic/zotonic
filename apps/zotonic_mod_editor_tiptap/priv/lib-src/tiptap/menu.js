// Copyright 2026 Zotonic. Apache-2.0.
//
// A small dropdown menu, used by the menu bar, the list style buttons and the
// right-click menu. Items: { label, icon, shortcut, checked, disabled, run, items }
// (items opens a submenu), { separator: true } or { header: 'Text' }.
import { createElement, ChevronRight, Check } from 'lucide';

let current = null;

export function closeMenu() {
    if (!current) return;
    const { root, onClose, restoreFocus } = current;
    current = null;
    root.remove();
    document.removeEventListener('pointerdown', outside, true);
    document.removeEventListener('keydown', keys, true);
    onClose?.();
    restoreFocus?.focus?.({ preventScroll: true });
}

export function isMenuOpen() { return Boolean(current); }

// A click next to an open menu only closes it; it doesn't also act on what is under it.
function outside(event) {
    if (!current || current.root.contains(event.target) || current.trigger?.contains(event.target)) return;
    event.preventDefault();
    event.stopPropagation();
    const swallow = click => { click.preventDefault(); click.stopPropagation(); };
    document.addEventListener('click', swallow, { capture: true, once: true });
    setTimeout(() => document.removeEventListener('click', swallow, true), 500);
    closeMenu();
}

function buttons(list) {
    return [...list.querySelectorAll(':scope > [role="menuitem"], :scope > [role="menuitemcheckbox"]')]
        .filter(button => !button.disabled);
}

function keys(event) {
    if (!current) return;
    const list = document.activeElement?.closest('.z-tiptap-menu') || current.root;
    const items = buttons(list);
    const index = items.indexOf(document.activeElement);
    const move = delta => {
        event.preventDefault();
        items[(index + delta + items.length) % items.length]?.focus();
    };
    if (event.key === 'Escape') {
        event.preventDefault(); event.stopPropagation();
        if (list !== current.root) { list.remove(); list.opener?.focus(); } else closeMenu();
    } else if (event.key === 'ArrowDown') move(1);
    else if (event.key === 'ArrowUp') move(-1);
    else if (event.key === 'Home') { event.preventDefault(); items[0]?.focus(); }
    else if (event.key === 'End') { event.preventDefault(); items[items.length - 1]?.focus(); }
    else if (event.key === 'ArrowRight' && document.activeElement?.getAttribute('aria-haspopup')) {
        event.preventDefault(); document.activeElement.click();
    } else if (event.key === 'ArrowLeft' && list !== current.root) {
        event.preventDefault(); list.remove(); list.opener?.focus();
    } else if (event.key === 'ArrowLeft' || event.key === 'ArrowRight') {
        current.onSide?.(event.key === 'ArrowLeft' ? -1 : 1, event);
    } else if (event.key === 'Tab') closeMenu();
}

function renderList(items, label) {
    const list = document.createElement('div');
    list.className = 'z-tiptap-menu';
    list.setAttribute('role', 'menu');
    if (label) list.setAttribute('aria-label', label);
    const hasChecks = items.some(item => item.checked !== undefined);
    for (const item of items) {
        if (item.separator) {
            const separator = document.createElement('div');
            separator.className = 'z-tiptap-menu-separator';
            separator.setAttribute('role', 'separator');
            list.append(separator);
            continue;
        }
        if (item.header) {
            const header = document.createElement('div');
            header.className = 'z-tiptap-menu-header';
            header.textContent = item.header;
            list.append(header);
            continue;
        }
        const button = document.createElement('button');
        button.type = 'button';
        button.setAttribute('role', item.checked !== undefined ? 'menuitemcheckbox' : 'menuitem');
        if (item.checked !== undefined) button.setAttribute('aria-checked', String(Boolean(item.checked)));
        button.disabled = Boolean(item.disabled);
        if (item.command) button.dataset.command = item.command;
        if (hasChecks) {
            const check = document.createElement('span');
            check.className = 'z-tiptap-menu-check';
            if (item.checked) check.append(createElement(Check, { width: 14, height: 14, 'aria-hidden': 'true' }));
            button.append(check);
        }
        if (item.icon) button.append(createElement(item.icon, { width: 16, height: 16, 'aria-hidden': 'true' }));
        else if (item.glyph !== undefined) {
            const glyph = document.createElement('span');
            glyph.className = 'z-tiptap-menu-glyph';
            glyph.textContent = item.glyph;
            glyph.setAttribute('aria-hidden', 'true');
            button.append(glyph);
        }
        const text = document.createElement('span');
        text.className = 'z-tiptap-menu-label';
        text.textContent = item.label;
        button.append(text);
        if (item.shortcut) {
            const shortcut = document.createElement('kbd');
            shortcut.textContent = item.shortcut;
            button.append(shortcut);
        }
        // Keep the editor's selection while using the menu.
        button.addEventListener('mousedown', event => event.preventDefault());
        if (item.items) {
            button.setAttribute('aria-haspopup', 'menu');
            button.setAttribute('aria-expanded', 'false');
            button.append(createElement(ChevronRight, { width: 14, height: 14, 'aria-hidden': 'true', class: 'z-tiptap-menu-more' }));
            const open = focus => {
                list.querySelectorAll(':scope > .z-tiptap-menu').forEach(sub => sub.remove());
                list.querySelectorAll('[aria-expanded="true"]').forEach(el => el.setAttribute('aria-expanded', 'false'));
                const sub = renderList(item.items, item.label);
                sub.classList.add('z-tiptap-submenu');
                sub.opener = button;
                sub.style.top = `${button.offsetTop - 5}px`;
                list.append(sub);
                button.setAttribute('aria-expanded', 'true');
                if (focus) buttons(sub)[0]?.focus();
            };
            button.addEventListener('click', () => open(true));
            button.addEventListener('mouseenter', () => open(false));
        } else {
            button.addEventListener('mouseenter', () => {
                list.querySelectorAll(':scope > .z-tiptap-menu').forEach(sub => sub.remove());
                list.querySelectorAll('[aria-expanded="true"]').forEach(el => el.setAttribute('aria-expanded', 'false'));
            });
            button.addEventListener('click', () => {
                if (button.disabled) return;
                const run = item.run;
                closeMenu();
                run?.();
            });
        }
        list.append(button);
    }
    return list;
}

// Opens a menu inside `host`, at `x`,`y` relative to the host, or under `trigger`.
export function openMenu({ host, items, label, trigger, x, y, onClose, onSide, returnFocus, focus = true }) {
    closeMenu();
    const root = renderList(items, label);
    root.classList.add('z-tiptap-menu-root');
    host.append(root);
    const hostRect = host.getBoundingClientRect();
    if (trigger) {
        const rect = trigger.getBoundingClientRect();
        x = rect.left - hostRect.left;
        y = rect.bottom - hostRect.top + 2;
    }
    // Keep the menu inside the editor's width.
    const width = root.offsetWidth || 0;
    root.style.left = `${Math.max(0, Math.min(x, hostRect.width - width))}px`;
    root.style.top = `${y}px`;
    current = { root, onClose, onSide, trigger, restoreFocus: trigger || returnFocus || null };
    document.addEventListener('pointerdown', outside, true);
    document.addEventListener('keydown', keys, true);
    if (focus) buttons(root)[0]?.focus({ preventScroll: true });
    return root;
}
