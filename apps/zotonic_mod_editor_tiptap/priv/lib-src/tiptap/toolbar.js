// Copyright 2026 Marc Worrell. Apache-2.0.
import {
    createElement, Link, FileSymlink, ImagePlus, Maximize, Search, FileCode2, ChevronDown, Table, Ellipsis, Plus
} from 'lucide';
import { commands, run, can, active } from './commands.js';
import { openMenu } from './menu.js';
import { listStyleItems, menuItems, MENUS } from './menubar.js';

const icons = { link: Link, zlink: FileSymlink, zmedia: ImagePlus, fullscreen: Maximize, search: Search, source: FileCode2 };
// Buttons that stay usable while the editor is not editable.
const ALWAYS = ['fullscreen', 'source', 'search'];
const ALIGN = ['alignLeft', 'alignCenter', 'alignRight'];
const INSERT = ['insertTable', 'horizontalRule', 'hardBreak'];
const FORMAT_BLOCKS = ['paragraph', 'h1', 'h2', 'h3', 'h4', 'h5', 'h6'];
const FORMAT_MORE = ['superscript', 'subscript', '|',
    { label: 'blocks', items: ['blockquote', 'codeBlock', 'aside', 'note', 'div', 'code', 'small'] }];

// What a toolbar control becomes in the More menu; null when it always stays.
function overflowEntry(child) {
    const name = child.dataset.command || child.querySelector('[data-command]')?.dataset.command;
    if (!name || ['format', 'more', 'fullscreen'].includes(name)) return null;
    if (name === 'align') return { label: 'align', items: ALIGN };
    if (name === 'table') return { label: 'table', items: MENUS.table };
    if (name === 'insert') return { label: 'insert', items: INSERT };
    return name;
}

// Alignment buttons next to each other, or the name 'align', become one dropdown.
export function groupAlign(controls) {
    const result = [];
    for (const name of controls) {
        if (name === 'align') result.push({ align: ALIGN });
        else if (ALIGN.includes(name)) {
            const last = result[result.length - 1];
            if (last?.align && !last.align.includes(name)) last.align.push(name);
            else result.push({ align: [name] });
        } else result.push(name);
    }
    return result;
}

// The toolbar. With config.small there are two sets: the default desktop set
// (toolbar, more) and the default small device set (small.toolbar, small.more),
// used when the editor is narrower than config.smallWidth (700 px).
export function toolbar(record, actions, label) {
    const { config } = record;
    if (!config.small) {
        const bar = buildBar(record, actions, label, config);
        whenResized(record, () => bar.fit());
        return bar;
    }
    const desktop = buildBar(record, actions, label, config);
    const small = buildBar(record, actions, label, { ...config, ...config.small });
    desktop.classList.add('is-desktop');
    small.classList.add('is-small');
    const wrapper = document.createElement('div');
    wrapper.className = 'z-tiptap-toolbars';
    wrapper.append(desktop, small);
    wrapper.useSmall = flag => {
        desktop.hidden = flag;
        small.hidden = !flag;
        wrapper.classList.toggle('is-small', flag);
    };
    wrapper.useSmall(false);
    wrapper.refresh = () => { desktop.refresh(); small.refresh(); };
    const breakpoint = config.smallWidth || 700;
    whenResized(record, width => {
        wrapper.useSmall(width < breakpoint);
        (width < breakpoint ? small : desktop).fit();
    });
    return wrapper;
}

function whenResized(record, callback) {
    if (typeof ResizeObserver !== 'function') return;
    let last = 0;
    const observer = new ResizeObserver(() => {
        const width = record.shell.clientWidth;
        if (width && width !== last) {
            last = width;
            callback(width);
        }
    });
    observer.observe(record.shell);
    record.editor.on('destroy', () => observer.disconnect());
}

function buildBar(record, actions, label, set) {
    const { editor, config } = record;
    const bar = document.createElement('div');
    bar.className = 'z-tiptap-toolbar';
    bar.setAttribute('role', 'group');
    bar.setAttribute('aria-label', label('toolbar'));
    const updates = [() => bar.setAttribute('aria-label', label('toolbar'))];
    const controls = groupAlign(set.toolbar || []);
    // Controls that did not fit on the line; they are shown in the More menu.
    let overflow = [];
    const sourceShown = () => Boolean(record.source);
    for (const name of controls) {
        if (name === '|') {
            const separator = document.createElement('span');
            separator.className = 'z-tiptap-separator';
            separator.setAttribute('aria-hidden', 'true');
            bar.append(separator);
        } else if (name === 'more') {
            bar.append(menuDropdown('more', Ellipsis, false,
                () => menuItems([...overflow, '|', ...(set.more || [])], { editor, actions, label }), true));
        } else if (name === 'insert') {
            bar.append(menuDropdown('insert', Plus, true, () => menuItems(INSERT, { editor, actions, label })));
        } else if (name.align) {
            bar.append(alignDropdown(name.align));
        } else if (name === 'format') {
            bar.append(formatDropdown());
        } else if (name === 'table') {
            bar.append(tableDropdown());
        } else {
            const command = commands[name];
            const custom = config.buttons?.[name];
            if (!command && !actions[name] && !custom) continue;
            const button = document.createElement('button');
            button.type = 'button';
            button.title = custom?.label || label(name);
            button.setAttribute('aria-label', button.title);
            button.dataset.command = name;
            const icon = command?.[0] || icons[name] || custom?.icon;
            if (icon) button.append(createElement(icon, { width: 18, height: 18, 'aria-hidden': 'true' }));
            else button.textContent = custom?.label || label(name);
            button.addEventListener('mousedown', event => event.preventDefault());
            button.addEventListener('click', () => {
                if (command) run(editor, name, label);
                else if (custom) custom.run(editor);
                else actions[name]();
                update();
            });
            // List buttons get an arrow that opens the list styles.
            let caret;
            if (config.listStyles && (name === 'bulletList' || name === 'orderedList')) {
                const group = document.createElement('span');
                group.className = 'z-tiptap-split';
                caret = document.createElement('button');
                caret.type = 'button';
                caret.className = 'z-tiptap-split-caret';
                caret.dataset.command = `${name}Style`;
                caret.setAttribute('aria-haspopup', 'menu');
                caret.setAttribute('aria-expanded', 'false');
                caret.append(createElement(ChevronDown, { width: 12, height: 12, 'aria-hidden': 'true' }));
                caret.addEventListener('mousedown', event => event.preventDefault());
                caret.addEventListener('click', () => {
                    if (caret.getAttribute('aria-expanded') === 'true') return;
                    caret.setAttribute('aria-expanded', 'true');
                    openMenu({
                        host: record.shell, trigger: caret, label: label(`${name}Style`),
                        items: listStyleItems(editor, name, label),
                        onClose: () => caret.setAttribute('aria-expanded', 'false')
                    });
                });
                group.append(button, caret);
                bar.append(group);
            } else bar.append(button);
            updates.push(() => {
                button.title = custom?.label || label(name);
                button.setAttribute('aria-label', button.title);
                button.disabled = sourceShown() ? !ALWAYS.includes(name) || name === 'search'
                    : !ALWAYS.includes(name) && (!editor.isEditable || (command ? !can(editor, name, label) : false));
                if (caret) {
                    caret.title = label(`${name}Style`);
                    caret.setAttribute('aria-label', caret.title);
                    caret.disabled = !editor.isEditable;
                }
                const pressed = command?.[2] ? active(editor, name)
                    : name === 'fullscreen' ? record.shell.classList.contains('is-fullscreen')
                        : name === 'source' ? sourceShown()
                            : name === 'search' ? Boolean(record.searchPanel) : null;
                if (pressed !== null) button.setAttribute('aria-pressed', String(pressed));
            });
        }
    }
    // An icon button that opens a menu. The More menu stays usable in the source view.
    function menuDropdown(name, icon, chevron, items, always = false) {
        const button = document.createElement('button');
        button.type = 'button';
        button.className = 'z-tiptap-dropdown';
        button.dataset.command = name;
        button.setAttribute('aria-haspopup', 'menu');
        button.setAttribute('aria-expanded', 'false');
        button.append(createElement(icon, { width: 18, height: 18, 'aria-hidden': 'true' }));
        if (chevron) button.append(createElement(ChevronDown, { width: 12, height: 12, 'aria-hidden': 'true' }));
        button.addEventListener('mousedown', event => event.preventDefault());
        button.addEventListener('click', () => {
            if (button.getAttribute('aria-expanded') === 'true') return;
            const list = items();
            if (!list.length) return;
            button.setAttribute('aria-expanded', 'true');
            openMenu({
                host: record.shell, trigger: button, label: label(name), items: list,
                onClose: () => button.setAttribute('aria-expanded', 'false')
            });
        });
        updates.push(() => {
            button.title = label(name);
            button.setAttribute('aria-label', button.title);
            button.disabled = !always && (sourceShown() || !editor.isEditable);
        });
        return button;
    }

    // A table icon that opens the same table menu as the menu bar.
    function tableDropdown() {
        const button = document.createElement('button');
        button.type = 'button';
        button.className = 'z-tiptap-dropdown';
        button.dataset.command = 'table';
        button.setAttribute('aria-haspopup', 'menu');
        button.setAttribute('aria-expanded', 'false');
        button.append(
            createElement(Table, { width: 18, height: 18, 'aria-hidden': 'true' }),
            createElement(ChevronDown, { width: 12, height: 12, 'aria-hidden': 'true' }));
        button.addEventListener('mousedown', event => event.preventDefault());
        button.addEventListener('click', () => {
            if (button.getAttribute('aria-expanded') === 'true') return;
            button.setAttribute('aria-expanded', 'true');
            openMenu({
                host: record.shell, trigger: button, label: label('table'),
                items: menuItems(MENUS.table, { editor, actions, label }),
                onClose: () => button.setAttribute('aria-expanded', 'false')
            });
        });
        updates.push(() => {
            button.title = label('table');
            button.setAttribute('aria-label', button.title);
            button.disabled = sourceShown() || !editor.isEditable;
            button.setAttribute('aria-pressed', String(editor.isActive('table')));
        });
        return button;
    }

    // The Paragraph dropdown: all headings, inline styles and a Blocks submenu.
    function formatDropdown() {
        const button = document.createElement('button');
        button.type = 'button';
        button.className = 'z-tiptap-dropdown z-tiptap-format';
        button.dataset.command = 'format';
        button.setAttribute('aria-haspopup', 'menu');
        button.setAttribute('aria-expanded', 'false');
        const text = document.createElement('span');
        text.className = 'z-tiptap-dropdown-label';
        button.append(text, createElement(ChevronDown, { width: 12, height: 12, 'aria-hidden': 'true' }));
        const current = () => editor.isActive('heading') ? `h${editor.getAttributes('heading').level}`
            : editor.isActive('codeBlock') ? 'codeBlock' : 'paragraph';
        button.addEventListener('mousedown', event => event.preventDefault());
        button.addEventListener('click', () => {
            if (button.getAttribute('aria-expanded') === 'true') return;
            button.setAttribute('aria-expanded', 'true');
            const selected = current();
            const headings = FORMAT_BLOCKS.map(block => ({
                label: label(block), icon: commands[block][0], command: block,
                checked: block === selected,
                disabled: !editor.isEditable || (block !== selected && !can(editor, block, label)),
                run: () => run(editor, block, label)
            }));
            const rest = menuItems(FORMAT_MORE, { editor, actions, label });
            openMenu({
                host: record.shell, trigger: button, label: label('format'),
                items: [{ header: label('headings') }, ...headings, { separator: true }, ...rest],
                onClose: () => button.setAttribute('aria-expanded', 'false')
            });
        });
        updates.push(() => {
            text.textContent = label(current());
            button.title = label('format');
            button.setAttribute('aria-label', button.title);
            button.disabled = sourceShown() || !editor.isEditable;
        });
        return button;
    }

    // One button that shows the current alignment and opens the choices.
    function alignDropdown(names) {
        const button = document.createElement('button');
        button.type = 'button';
        button.className = 'z-tiptap-dropdown';
        button.dataset.command = 'align';
        button.setAttribute('aria-haspopup', 'menu');
        button.setAttribute('aria-expanded', 'false');
        const current = () => names.find(name => active(editor, name)) || names[0];
        let shown;
        const draw = () => {
            const name = current();
            if (name === shown) return;
            shown = name;
            button.replaceChildren(
                createElement(commands[name][0], { width: 18, height: 18, 'aria-hidden': 'true' }),
                createElement(ChevronDown, { width: 12, height: 12, 'aria-hidden': 'true' }));
        };
        button.addEventListener('mousedown', event => event.preventDefault());
        button.addEventListener('click', () => {
            if (button.getAttribute('aria-expanded') === 'true') return;
            button.setAttribute('aria-expanded', 'true');
            const selected = current();
            openMenu({
                host: record.shell, trigger: button, label: label('alignment'),
                items: names.map(name => ({
                    label: label(name), icon: commands[name][0], command: name,
                    checked: name === selected,
                    disabled: !editor.isEditable || !can(editor, name, label),
                    run: () => run(editor, name, label)
                })),
                onClose: () => button.setAttribute('aria-expanded', 'false')
            });
        });
        updates.push(() => {
            draw();
            button.title = `${label('alignment')}: ${label(current())}`;
            button.setAttribute('aria-label', button.title);
            button.disabled = sourceShown() || !editor.isEditable;
        });
        return button;
    }

    function update() { updates.forEach(fn => fn()); }
    editor.on('transaction', update);
    editor.on('update', update);
    update();
    bar.refresh = update;

    // Moves controls from the end into the More menu until the toolbar is one line.
    bar.fit = () => {
        const children = [...bar.children];
        children.forEach(child => { child.hidden = false; });
        overflow = [];
        const more = bar.querySelector(':scope > [data-command="more"]');
        if (!more || bar.hidden) return;
        // Separators sit a little lower than buttons, so only buttons count.
        const wraps = () => {
            const visible = children.filter(child => !child.hidden && !child.classList.contains('z-tiptap-separator'));
            const first = visible[0];
            return visible.some(child => child.offsetTop >= first.offsetTop + first.offsetHeight / 2);
        };
        // From the end, but undo and redo (also Ctrl+Z and Ctrl+Y) go first.
        const last = ['undo', 'redo'];
        const movable = children.filter(child => overflowEntry(child) !== null);
        const candidates = [...movable.filter(child => last.includes(overflowEntry(child))),
            ...movable.filter(child => !last.includes(overflowEntry(child))).reverse()];
        for (const child of candidates) {
            if (!wraps()) break;
            child.hidden = true;
        }
        // Separators next to hidden controls are not needed.
        let previousVisible = null;
        for (const child of children) {
            if (!child.classList.contains('z-tiptap-separator')) {
                if (!child.hidden) previousVisible = child;
                continue;
            }
            const next = children.slice(children.indexOf(child) + 1).find(other => !other.hidden);
            child.hidden = !previousVisible || previousVisible.classList.contains('z-tiptap-separator')
                || !next || next.classList.contains('z-tiptap-separator') || next === more;
            if (!child.hidden) previousVisible = child;
        }
        // In the More menu in toolbar order.
        overflow = children.filter(child => child.hidden && overflowEntry(child) !== null).map(overflowEntry);
    };
    return bar;
}
