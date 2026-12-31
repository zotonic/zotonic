// Copyright 2026 Marc Worrell. Apache-2.0.
//
// The editor commands, shared by the toolbar, the menu bar and the right-click
// menu: [icon, run(chain, label), active].
import {
    Undo2, Redo2, Bold, Italic, Underline, Strikethrough,
    List, ListOrdered, IndentIncrease, IndentDecrease, Quote, Code, CodeXml,
    Unlink, RemoveFormatting, AlignLeft, AlignCenter, AlignRight, Subscript, Superscript,
    WrapText, Minus, ArrowLeftToLine, ArrowRightToLine, PanelRight, StickyNote,
    Heading1, Heading2, Heading3, Heading4, Heading5, Heading6, Pilcrow, Table,
    BetweenHorizontalStart, BetweenHorizontalEnd, BetweenVerticalStart, BetweenVerticalEnd,
    Trash2, TextSelect, SquareDashed, ALargeSmall
} from 'lucide';

const heading = (icon, level) => [icon, chain => chain.toggleHeading({ level }), ['heading', { level }]];

export const commands = {
    undo: [Undo2, chain => chain.undo()],
    redo: [Redo2, chain => chain.redo()],
    selectAll: [TextSelect, chain => chain.selectAll()],
    bold: [Bold, chain => chain.toggleBold(), 'bold'],
    italic: [Italic, chain => chain.toggleItalic(), 'italic'],
    underline: [Underline, chain => chain.toggleUnderline(), 'underline'],
    strike: [Strikethrough, chain => chain.toggleStrike(), 'strike'],
    subscript: [Subscript, chain => chain.toggleSubscript(), 'subscript'],
    superscript: [Superscript, chain => chain.toggleSuperscript(), 'superscript'],
    code: [CodeXml, chain => chain.toggleCode(), 'code'],
    small: [ALargeSmall, chain => chain.toggleSmall(), 'html_small'],
    paragraph: [Pilcrow, chain => chain.setParagraph(), 'paragraph'],
    h1: heading(Heading1, 1), h2: heading(Heading2, 2), h3: heading(Heading3, 3),
    h4: heading(Heading4, 4), h5: heading(Heading5, 5), h6: heading(Heading6, 6),
    bulletList: [List, chain => chain.toggleBulletList(), 'bulletList'],
    orderedList: [ListOrdered, chain => chain.toggleOrderedList(), 'orderedList'],
    indent: [IndentIncrease, chain => chain.sinkListItem('listItem')],
    outdent: [IndentDecrease, chain => chain.liftListItem('listItem')],
    blockquote: [Quote, chain => chain.toggleBlockquote(), 'blockquote'],
    aside: [PanelRight, chain => chain.toggleAside(), 'aside'],
    note: [StickyNote, (chain, label) => chain.toggleAdmonition(label('note')), 'admonition'],
    codeBlock: [Code, chain => chain.toggleCodeBlock(), 'codeBlock'],
    // Puts the selected blocks in a <div>, or takes them out again.
    div: [SquareDashed, chain => chain.toggleWrap('html_div'), 'html_div'],
    alignLeft: [AlignLeft, chain => chain.setTextAlign('left'), { textAlign: 'left' }],
    alignCenter: [AlignCenter, chain => chain.setTextAlign('center'), { textAlign: 'center' }],
    alignRight: [AlignRight, chain => chain.setTextAlign('right'), { textAlign: 'right' }],
    ltr: [ArrowLeftToLine, chain => chain.updateAttributes('paragraph', { dir: 'ltr' }).updateAttributes('heading', { dir: 'ltr' })],
    rtl: [ArrowRightToLine, chain => chain.updateAttributes('paragraph', { dir: 'rtl' }).updateAttributes('heading', { dir: 'rtl' })],
    horizontalRule: [Minus, chain => chain.setHorizontalRule()],
    hardBreak: [WrapText, chain => chain.setHardBreak()],
    unlink: [Unlink, chain => chain.extendMarkRange('link').unsetLink()],
    removeFormat: [RemoveFormatting, chain => chain.unsetAllMarks().clearNodes()],
    // Tables
    insertTable: [Table, chain => chain.insertTable({ rows: 3, cols: 3, withHeaderRow: true })],
    addRowBefore: [BetweenHorizontalStart, chain => chain.addRowBefore()],
    addRowAfter: [BetweenHorizontalEnd, chain => chain.addRowAfter()],
    addColumnBefore: [BetweenVerticalStart, chain => chain.addColumnBefore()],
    addColumnAfter: [BetweenVerticalEnd, chain => chain.addColumnAfter()],
    deleteRow: [null, chain => chain.deleteRow()],
    deleteColumn: [null, chain => chain.deleteColumn()],
    toggleHeaderRow: [null, chain => chain.toggleHeaderRow()],
    toggleHeaderCell: [null, chain => chain.toggleHeaderCell()],
    mergeCells: [null, chain => chain.mergeCells()],
    splitCell: [null, chain => chain.splitCell()],
    deleteTable: [Trash2, chain => chain.deleteTable()]
};

// The commands of the Table drop-down in the toolbar, in order.
export const tableCommands = ['insertTable', 'addRowBefore', 'addRowAfter', 'addColumnBefore', 'addColumnAfter',
    'deleteRow', 'deleteColumn', 'toggleHeaderRow', 'mergeCells', 'splitCell', 'deleteTable'];

export function run(editor, name, label) {
    const command = commands[name];
    return command ? command[1](editor.chain().focus(), label).run() : false;
}

export function can(editor, name, label) {
    const command = commands[name];
    if (!command || !editor.isEditable) return false;
    try { return command[1](editor.can().chain(), label).run(); } catch { return false; }
}

export function active(editor, name) {
    const spec = commands[name]?.[2];
    if (!spec) return false;
    return Array.isArray(spec) ? editor.isActive(...spec) : editor.isActive(spec);
}
