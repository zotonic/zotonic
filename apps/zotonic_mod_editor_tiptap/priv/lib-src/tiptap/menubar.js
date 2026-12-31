// Copyright 2026 Zotonic. Apache-2.0.
//
// The menu bar (Edit, Insert, Format, Table, Tools) and the list style menus.
// Menus are built when they open, so they always show the current state.
import { Link, FileSymlink, ImagePlus, Maximize, Search, FileCode2, Settings2, TableProperties } from 'lucide';
import { commands, run, can, active } from './commands.js';
import { openMenu } from './menu.js';
import { BULLET_STYLES, NUMBER_STYLES, currentListStyle } from './list-style.js';

const actionIcons = {
    link: Link, zlink: FileSymlink, zmedia: ImagePlus, fullscreen: Maximize, search: Search, source: FileCode2,
    cellProperties: Settings2, tableProperties: TableProperties
};
const SHORTCUTS = { undo: 'Z', redo: 'Y', bold: 'B', italic: 'I', underline: 'U', selectAll: 'A', search: 'F' };

export function shortcut(name) {
    if (!SHORTCUTS[name]) return undefined;
    const mac = /Mac|iP(hone|ad|od)/.test(navigator.platform || navigator.userAgent || '');
    return `${mac ? '⌘' : 'Ctrl+'}${SHORTCUTS[name]}`;
}

// Turns a list of names into menu items; '|' is a separator, unavailable entries are left out.
export function menuItems(names, { editor, actions, label }) {
    const items = [];
    for (const entry of names) {
        if (entry === '|') {
            if (items.length && !items[items.length - 1].separator) items.push({ separator: true });
            continue;
        }
        if (typeof entry === 'object') {
            const sub = menuItems(entry.items, { editor, actions, label }).filter(item => !item.separator);
            if (sub.length) items.push({ label: label(entry.label), items: sub });
            continue;
        }
        const command = commands[entry];
        if (command) {
            // Leave out commands of extensions that are not loaded.
            const [icon, runner] = command;
            try { runner(editor.can().chain(), label); } catch { continue; }
            const spec = command[2];
            items.push({
                label: label(entry), icon: icon || undefined, command: entry, shortcut: shortcut(entry),
                disabled: !can(editor, entry, label),
                checked: spec && ['bold', 'italic', 'underline', 'strike', 'subscript', 'superscript', 'code', 'small'].includes(entry)
                    ? active(editor, entry) : undefined,
                run: () => run(editor, entry, label)
            });
        } else if (actions[entry]) {
            const always = ['fullscreen', 'source'].includes(entry);
            items.push({
                label: label(entry), icon: actionIcons[entry], command: entry, shortcut: shortcut(entry),
                disabled: !always && (!editor.isEditable
                    || (['cellProperties', 'tableProperties'].includes(entry) && !editor.isActive('table'))),
                run: actions[entry]
            });
        }
    }
    while (items.length && items[items.length - 1].separator) items.pop();
    return items;
}

export const MENUS = {
    edit: ['undo', 'redo', '|', 'selectAll', '|', 'search'],
    insert: ['link', 'zlink', 'zmedia', '|', 'insertTable', 'horizontalRule', 'hardBreak'],
    format: ['bold', 'italic', 'underline', 'strike', 'superscript', 'subscript', 'code', 'small', '|',
        { label: 'headings', items: ['paragraph', 'h1', 'h2', 'h3', 'h4', 'h5', 'h6'] },
        { label: 'blocks', items: ['blockquote', 'codeBlock', 'aside', 'note', 'div'] },
        { label: 'align', items: ['alignLeft', 'alignCenter', 'alignRight', '|', 'ltr', 'rtl'] },
        '|', 'removeFormat'],
    table: ['insertTable', '|', 'addRowBefore', 'addRowAfter', 'addColumnBefore', 'addColumnAfter', '|',
        'deleteRow', 'deleteColumn', '|', 'toggleHeaderRow', 'toggleHeaderCell', 'mergeCells', 'splitCell', '|',
        'cellProperties', 'tableProperties', '|', 'deleteTable'],
    tools: ['source', 'fullscreen']
};

export function menubar(record, actions, label) {
    const { editor, config } = record;
    const names = Array.isArray(config.menubar) ? config.menubar : Object.keys(MENUS);
    const definitions = { ...MENUS, ...(config.menus || {}) };
    const bar = document.createElement('div');
    bar.className = 'z-tiptap-menubar';
    bar.setAttribute('role', 'menubar');
    bar.setAttribute('aria-label', label('menubar'));
    const triggers = [];
    const open = (trigger, name) => {
        triggers.forEach(other => other.setAttribute('aria-expanded', 'false'));
        trigger.setAttribute('aria-expanded', 'true');
        const items = menuItems(definitions[name] || [], { editor, actions, label });
        openMenu({
            host: record.shell, trigger, label: label(name), items: items.length ? items : [{ label: label('empty'), disabled: true }],
            onClose: () => trigger.setAttribute('aria-expanded', 'false'),
            // Left and right arrows move to the next menu, like a desktop menu bar.
            onSide: delta => {
                const next = triggers[(triggers.indexOf(trigger) + delta + triggers.length) % triggers.length];
                open(next, next.dataset.menu);
            }
        });
    };
    for (const name of names) {
        const trigger = document.createElement('button');
        trigger.type = 'button';
        trigger.dataset.menu = name;
        trigger.textContent = label(name);
        trigger.setAttribute('role', 'menuitem');
        trigger.setAttribute('aria-haspopup', 'menu');
        trigger.setAttribute('aria-expanded', 'false');
        trigger.addEventListener('mousedown', event => event.preventDefault());
        trigger.addEventListener('click', () => {
            if (trigger.getAttribute('aria-expanded') === 'true') return;
            open(trigger, name);
        });
        trigger.addEventListener('keydown', event => {
            if (event.key === 'ArrowDown') { event.preventDefault(); open(trigger, name); }
        });
        triggers.push(trigger);
        bar.append(trigger);
    }
    const update = () => {
        bar.setAttribute('aria-label', label('menubar'));
        triggers.forEach(trigger => { trigger.textContent = label(trigger.dataset.menu); });
    };
    editor.on('transaction', update);
    return bar;
}

const GLYPHS = { '': '•', circle: '○', square: '■', a: 'a.', A: 'A.', i: 'i.', I: 'I.' };
const NUMBER_LABELS = { '': 'listDefault', a: 'lowerAlpha', A: 'upperAlpha', i: 'lowerRoman', I: 'upperRoman' };
const BULLET_LABELS = { '': 'listDefault', circle: 'circle', square: 'square' };

export function listStyleItems(editor, listType, label) {
    const styles = listType === 'orderedList' ? NUMBER_STYLES : BULLET_STYLES;
    const names = listType === 'orderedList' ? NUMBER_LABELS : BULLET_LABELS;
    const current = currentListStyle(editor, listType);
    const items = [{ header: label(listType) }, ...styles.map(style => ({
        label: label(names[style]),
        glyph: style === '' && listType === 'orderedList' ? '1.' : GLYPHS[style],
        checked: current === style,
        disabled: !editor.isEditable,
        run: () => editor.chain().focus().setListStyle(listType, style).run()
    }))];
    if (current !== null) {
        items.push({ separator: true }, {
            label: label('noList'), disabled: !editor.isEditable,
            run: () => run(editor, listType, label)
        });
    }
    return items;
}

