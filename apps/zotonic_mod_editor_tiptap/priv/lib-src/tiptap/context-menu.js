// Copyright 2026 Zotonic. Apache-2.0.
//
// The right-click menu: a short menu for what is under the mouse. Shift +
// right-click still opens the browser's own menu (spelling, paste).
import { ExternalLink } from 'lucide';
import { openMenu, closeMenu } from './menu.js';
import { menuItems } from './menubar.js';
import { safeUrl } from './content.js';

const TABLE = ['addRowBefore', 'addRowAfter', 'addColumnBefore', 'addColumnAfter', '|',
    'deleteRow', 'deleteColumn', '|', 'mergeCells', 'splitCell', '|', 'cellProperties', 'tableProperties'];

export function contextMenu(record, actions, label) {
    const editor = record.editor;
    const handler = event => {
        if (event.shiftKey || !editor.isEditable) return;
        // Put the cursor where the mouse is, unless that is inside the selection.
        let point = null;
        try { point = editor.view.posAtCoords({ left: event.clientX, top: event.clientY }); } catch { point = null; }
        const { from, to } = editor.state.selection;
        if (point && (point.pos < from || point.pos > to)) editor.commands.setTextSelection(point.pos);
        const options = { editor, actions, label };
        let items = [];
        if (editor.isActive('link')) {
            const href = safeUrl(editor.getAttributes('link').href);
            items.push(...menuItems(['link'], options), {
                label: label('openLink'), icon: ExternalLink, disabled: !href,
                run: () => window.open(href, '_blank', 'noopener')
            }, ...menuItems(['unlink'], options), { separator: true });
        }
        items.push(...menuItems(['zlink', 'zmedia'], options));
        if (editor.isActive('table')) {
            const table = menuItems(TABLE, options);
            if (table.length) items.push({ separator: true }, { header: label('table') }, ...table);
        }
        items = items.filter((item, i, list) => !item.separator || (i > 0 && !list[i - 1].separator));
        if (items[items.length - 1]?.separator) items.pop();
        if (!items.length) return;
        event.preventDefault();
        const rect = record.shell.getBoundingClientRect();
        openMenu({
            host: record.shell, items, label: label('contextMenu'),
            x: event.clientX - rect.left, y: event.clientY - rect.top,
            returnFocus: editor.view.dom
        });
    };
    editor.view.dom.addEventListener('contextmenu', handler);
    editor.on('destroy', () => {
        editor.view.dom.removeEventListener('contextmenu', handler);
        closeMenu();
    });
}
