// Copyright 2026 Zotonic. Apache-2.0.
//
// Table and cell properties: the HTML attributes TinyMCE tables use (border,
// cellpadding, width, valign, ...) and a caption. Built on Tiptap's public API:
// global attributes, and the Table extension's own `View` option for showing the
// caption in the editor.
import { Extension } from '@tiptap/core';
import { TableView } from '@tiptap/extension-table';
import { rememberSelection, restoreSelection } from './selection.js';

function plain(names) {
    return Object.fromEntries(names.map(name => [name, { default: null, parseHTML: el => el.getAttribute(name) }]));
}

export const TableAttributes = Extension.create({
    name: 'zTableAttributes',
    addGlobalAttributes() {
        return [{
            types: ['table'],
            attributes: {
                ...plain(['border', 'cellpadding', 'cellspacing', 'width', 'align', 'summary', 'style']),
                // The caption text; content.js moves <caption> into data-caption and back.
                caption: {
                    default: null,
                    parseHTML: el => el.getAttribute('data-caption'),
                    renderHTML: attrs => attrs.caption ? { 'data-caption': attrs.caption } : {}
                }
            }
        }, {
            types: ['tableCell', 'tableHeader'],
            attributes: plain(['valign', 'width', 'height', 'scope'])
        }, {
            types: ['tableRow'],
            attributes: plain(['align', 'valign', 'style'])
        }];
    }
});

// Shows the caption above the table in the editor. The caption is edited in the
// Table properties dialog, so it is not editable in place.
export class CaptionTableView extends TableView {
    constructor(node, cellMinWidth, view, HTMLAttributes = {}) {
        const { 'data-caption': _caption, ...attributes } = HTMLAttributes;
        super(node, cellMinWidth, view, attributes);
        this.caption = document.createElement('caption');
        this.caption.contentEditable = 'false';
        this.table.prepend(this.caption);
        this.renderCaption(node);
    }

    renderCaption(node) {
        this.caption.textContent = node.attrs.caption || '';
        this.caption.hidden = !node.attrs.caption;
    }

    update(node) {
        // Redraw when the table's own attributes change, such as border or width.
        const changed = Object.keys(node.attrs).some(key => key !== 'colwidth' && node.attrs[key] !== this.node.attrs[key]);
        if (changed && node.type === this.node.type) return false;
        if (!super.update(node)) return false;
        this.renderCaption(node);
        return true;
    }
}

function escape(text) {
    const div = document.createElement('div');
    div.textContent = text;
    return div.innerHTML;
}

function field(id, label, control, help) {
    return `<div class="form-group"><label class="control-label" for="${id}">${escape(label)}</label>${control}`
        + (help ? `<p class="help-block">${escape(help)}</p>` : '') + '</div>';
}

function select(id, options) {
    return `<select class="form-control" id="${id}">`
        + options.map(([value, text]) => `<option value="${escape(value)}">${escape(text)}</option>`).join('')
        + '</select>';
}

function input(id) {
    return `<input type="text" class="form-control" id="${id}">`;
}

function checkbox(id, label) {
    return `<div class="checkbox"><label><input type="checkbox" id="${id}"> ${escape(label)}</label></div>`;
}

// Opens a Zotonic dialog when available, otherwise a panel under the toolbar.
function openDialog(record, { title, body, values, onApply, label }) {
    const editor = record.editor;
    rememberSelection(editor);
    const html = `<form class="z-tiptap-properties">${body}</form>`;
    const apply = root => {
        restoreSelection(editor);
        onApply(id => root.querySelector(`#${id}`));
        editor.commands.focus();
    };
    const fill = root => {
        for (const [id, value] of Object.entries(values)) {
            const el = root.querySelector(`#${id}`);
            if (!el) continue;
            if (el.type === 'checkbox') el.checked = Boolean(value);
            else {
                if (el.localName === 'select' && value && ![...el.options].some(option => option.value === value)) {
                    el.add(new Option(value, value));
                }
                el.value = value ?? '';
            }
        }
    };
    const $ = window.jQuery;
    if ($?.dialogAdd) {
        const footer = '<div class="modal-footer">'
            + `<button type="button" class="btn btn-default z-dialog-cancel-button">${escape(label('cancel'))}</button>`
            + `<button type="button" class="btn btn-primary z-dialog-ok-button">${escape(label('ok'))}</button></div>`;
        const dialog = $.dialogAdd({ title: escape(title), text: html + footer, level: 'top' });
        if (!dialog) return;
        const root = dialog[0];
        fill(root);
        const close = () => $.dialogClose({ level: Number(dialog.attr('data-modal-level')) });
        dialog.find('.z-dialog-cancel-button').on('click', () => { close(); restoreSelection(editor); editor.commands.focus(); });
        dialog.find('.z-dialog-ok-button').on('click', () => { apply(root); close(); });
        dialog.find('form').on('submit', event => { event.preventDefault(); apply(root); close(); });
        return;
    }
    record.panel?.remove();
    const panel = document.createElement('div');
    panel.className = 'z-tiptap-link-panel z-tiptap-properties-panel';
    panel.setAttribute('role', 'group');
    panel.setAttribute('aria-label', title);
    panel.innerHTML = `<strong class="z-tiptap-link-heading">${escape(title)}</strong>${html}`;
    fill(panel);
    const close = () => { panel.remove(); record.panel = null; };
    for (const [key, action] of [['ok', () => { apply(panel); close(); }],
        ['cancel', () => { close(); restoreSelection(editor); editor.commands.focus(); }]]) {
        const button = document.createElement('button');
        button.type = 'button';
        button.textContent = label(key);
        button.addEventListener('click', action);
        panel.append(button);
    }
    panel.querySelector('form').addEventListener('submit', event => { event.preventDefault(); apply(panel); close(); });
    record.toolbar.after(panel);
    record.panel = panel;
    panel.querySelector('input, select')?.focus();
}

function hasHeaderRow(editor) {
    const { $from } = editor.state.selection;
    for (let depth = $from.depth; depth > 0; depth--) {
        const node = $from.node(depth);
        if (node.type.name === 'table') {
            const row = node.firstChild;
            let header = row?.childCount > 0;
            row?.forEach(cell => { if (cell.type.name !== 'tableHeader') header = false; });
            return header;
        }
    }
    return false;
}

export function tableProperties(record, label) {
    const editor = record.editor;
    if (!editor.isActive('table')) return;
    const attrs = editor.getAttributes('table');
    const p = `z-tiptap-table-${Date.now()}`;
    const header = hasHeaderRow(editor);
    openDialog(record, {
        title: label('tableProperties'),
        label,
        body: '<div class="row">'
            + `<div class="col-sm-6">${field(`${p}-width`, label('width'), input(`${p}-width`), label('widthHelp'))}</div>`
            + `<div class="col-sm-6">${field(`${p}-align`, label('alignment'), select(`${p}-align`,
                [['', label('none')], ['left', label('alignLeft')], ['center', label('alignCenter')], ['right', label('alignRight')]]))}</div>`
            + '</div><div class="row">'
            + `<div class="col-sm-6">${field(`${p}-border`, label('border'), select(`${p}-border`,
                [['', label('default')], ['0', label('noBorder')], ['1', label('thinBorder')]]))}</div>`
            + `<div class="col-sm-6">${field(`${p}-cellpadding`, label('cellPadding'), select(`${p}-cellpadding`,
                [['', label('default')], ['0', label('noPadding')], ['4', label('smallPadding')], ['8', label('largePadding')]]))}</div>`
            + '</div>'
            + field(`${p}-caption`, label('caption'), input(`${p}-caption`), label('captionHelp'))
            + field(`${p}-class`, label('cssClass'), input(`${p}-class`), label('tableClassHelp'))
            + checkbox(`${p}-header`, label('headerRow')),
        values: {
            [`${p}-width`]: attrs.width || '', [`${p}-align`]: attrs.align || '',
            [`${p}-border`]: attrs.border ?? '', [`${p}-cellpadding`]: attrs.cellpadding ?? '',
            [`${p}-caption`]: attrs.caption || '', [`${p}-class`]: attrs.class || '',
            [`${p}-header`]: header
        },
        onApply: get => {
            const value = name => get(`${p}-${name}`)?.value.trim() || null;
            const chain = editor.chain().focus().updateAttributes('table', {
                width: value('width'), align: value('align'), border: value('border'),
                cellpadding: value('cellpadding'), caption: value('caption'), class: value('class')
            });
            if (get(`${p}-header`).checked !== header) chain.toggleHeaderRow();
            chain.run();
        }
    });
}

export function cellProperties(record, label) {
    const editor = record.editor;
    if (!editor.isActive('tableCell') && !editor.isActive('tableHeader')) return;
    const isHeader = editor.isActive('tableHeader');
    const attrs = editor.getAttributes(isHeader ? 'tableHeader' : 'tableCell');
    const p = `z-tiptap-cell-${Date.now()}`;
    openDialog(record, {
        title: label('cellProperties'),
        label,
        body: '<div class="row">'
            + `<div class="col-sm-6">${field(`${p}-align`, label('alignment'), select(`${p}-align`,
                [['', label('none')], ['left', label('alignLeft')], ['center', label('alignCenter')], ['right', label('alignRight')]]))}</div>`
            + `<div class="col-sm-6">${field(`${p}-valign`, label('verticalAlignment'), select(`${p}-valign`,
                [['', label('none')], ['top', label('top')], ['middle', label('middle')], ['bottom', label('bottom')]]))}</div>`
            + '</div>'
            + field(`${p}-class`, label('cssClass'), input(`${p}-class`))
            + checkbox(`${p}-header`, label('headerCell')),
        values: {
            [`${p}-align`]: attrs.align || '', [`${p}-valign`]: attrs.valign || '',
            [`${p}-class`]: attrs.class || '', [`${p}-header`]: isHeader
        },
        onApply: get => {
            const value = name => get(`${p}-${name}`)?.value.trim() || null;
            const update = { align: value('align'), valign: value('valign'), class: value('class') };
            const chain = editor.chain().focus()
                .updateAttributes('tableCell', update).updateAttributes('tableHeader', update);
            if (get(`${p}-header`).checked !== isHeader) chain.toggleHeaderCell();
            chain.run();
        }
    });
}
