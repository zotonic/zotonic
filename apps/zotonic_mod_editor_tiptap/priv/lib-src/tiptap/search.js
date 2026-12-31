// Copyright 2026 Zotonic. Apache-2.0.
//
// Find and replace: a Tiptap extension with a ProseMirror plugin that highlights
// the matches with decorations, and a bar under the toolbar to use it.
import { Extension } from '@tiptap/core';
import { Plugin, PluginKey, TextSelection } from '@tiptap/pm/state';
import { Decoration, DecorationSet } from '@tiptap/pm/view';

export const searchKey = new PluginKey('zSearch');

const EMPTY = { query: '', caseSensitive: false, wholeWord: false, index: 0, matches: [] };

function escapeRegExp(text) {
    return text.replace(/[.*+?^${}()|[\]\\]/g, '\\$&');
}

// Matches within each text block; inline nodes such as images break a match.
export function findMatches(doc, { query, caseSensitive, wholeWord }) {
    if (!query) return [];
    const flags = caseSensitive ? 'gu' : 'giu';
    const source = escapeRegExp(query);
    const pattern = new RegExp(wholeWord ? `(?<![\\p{L}\\p{N}_])${source}(?![\\p{L}\\p{N}_])` : source, flags);
    const matches = [];
    doc.descendants((node, pos) => {
        if (!node.isTextblock) return true;
        let text = '';
        const positions = [];
        node.forEach((child, offset) => {
            if (child.isText) {
                for (let i = 0; i < child.text.length; i++) positions.push(pos + 1 + offset + i);
                text += child.text;
            } else {
                positions.push(-1);
                text += '￼';
            }
        });
        for (const match of text.matchAll(pattern)) {
            if (!match[0].length) continue;
            const from = positions[match.index];
            const to = positions[match.index + match[0].length - 1];
            if (from >= 0 && to >= 0) matches.push({ from, to: to + 1 });
        }
        return false;
    });
    return matches;
}

function compute(doc, search, index = search.index) {
    const matches = findMatches(doc, search);
    return { ...search, matches, index: matches.length ? Math.min(Math.max(index, 0), matches.length - 1) : 0 };
}

export const Search = Extension.create({
    name: 'zSearch',
    addOptions() {
        return { open: null };
    },
    addProseMirrorPlugins() {
        return [new Plugin({
            key: searchKey,
            state: {
                init: () => EMPTY,
                apply(tr, value) {
                    const meta = tr.getMeta(searchKey);
                    if (meta) return compute(tr.doc, { ...value, ...meta }, meta.index ?? 0);
                    if (tr.docChanged && value.query) {
                        // Keep the current match close to where it was.
                        const anchor = value.matches[value.index] ? tr.mapping.map(value.matches[value.index].from) : 0;
                        const next = compute(tr.doc, value, 0);
                        const index = next.matches.findIndex(match => match.from >= anchor);
                        return { ...next, index: index < 0 ? 0 : index };
                    }
                    return value;
                }
            },
            props: {
                decorations(state) {
                    const { matches, index } = searchKey.getState(state);
                    if (!matches.length) return null;
                    return DecorationSet.create(state.doc, matches.map((match, i) =>
                        Decoration.inline(match.from, match.to, {
                            class: i === index ? 'z-tiptap-search-match is-current' : 'z-tiptap-search-match'
                        })));
                }
            }
        })];
    },
    addCommands() {
        const go = (state, tr, dispatch, index) => {
            const { matches } = searchKey.getState(state);
            if (!matches.length) return false;
            const i = (index + matches.length) % matches.length;
            if (dispatch) {
                tr.setMeta(searchKey, { index: i })
                    .setSelection(TextSelection.create(tr.doc, matches[i].from, matches[i].to)).scrollIntoView();
            }
            return true;
        };
        return {
            setSearch: options => ({ tr, dispatch }) => {
                if (dispatch) tr.setMeta(searchKey, { ...options, index: 0 });
                return true;
            },
            clearSearch: () => ({ tr, dispatch }) => {
                if (dispatch) tr.setMeta(searchKey, { query: '', index: 0 });
                return true;
            },
            searchNext: () => ({ state, tr, dispatch }) => go(state, tr, dispatch, searchKey.getState(state).index + 1),
            searchPrevious: () => ({ state, tr, dispatch }) => go(state, tr, dispatch, searchKey.getState(state).index - 1),
            searchCurrent: () => ({ state, tr, dispatch }) => go(state, tr, dispatch, searchKey.getState(state).index),
            replaceCurrent: replacement => ({ state, tr, dispatch }) => {
                const { matches, index } = searchKey.getState(state);
                const match = matches[index];
                if (!match) return false;
                if (dispatch) {
                    if (replacement) tr.insertText(replacement, match.from, match.to);
                    else tr.delete(match.from, match.to);
                }
                return true;
            },
            replaceAll: replacement => ({ state, tr, dispatch }) => {
                const { matches } = searchKey.getState(state);
                if (!matches.length) return false;
                if (dispatch) {
                    for (const match of [...matches].reverse()) {
                        if (replacement) tr.insertText(replacement, match.from, match.to);
                        else tr.delete(match.from, match.to);
                    }
                }
                return true;
            }
        };
    },
    addKeyboardShortcuts() {
        return { 'Mod-f': () => (this.options.open ? (this.options.open(), true) : false) };
    }
});

// The bar under the toolbar.
export function openSearch(record, label) {
    const editor = record.editor;
    if (record.searchPanel) {
        record.searchPanel.querySelector('input').select();
        record.searchPanel.querySelector('input').focus();
        return;
    }
    const panel = document.createElement('div');
    panel.className = 'z-tiptap-link-panel z-tiptap-search-panel';
    panel.setAttribute('role', 'search');
    panel.setAttribute('aria-label', label('search'));
    const make = (tag, props) => Object.assign(document.createElement(tag), props);
    const find = make('input', { type: 'text', placeholder: label('find'), className: 'z-tiptap-search-find' });
    find.setAttribute('aria-label', label('find'));
    const count = make('span', { className: 'z-tiptap-search-count' });
    count.setAttribute('role', 'status');
    const replace = make('input', { type: 'text', placeholder: label('replaceWith'), className: 'z-tiptap-search-replace' });
    replace.setAttribute('aria-label', label('replaceWith'));
    const checkbox = key => {
        const box = make('input', { type: 'checkbox' });
        const wrapper = make('label', { className: 'z-tiptap-search-option' });
        wrapper.append(box, document.createTextNode(` ${label(key)}`));
        return [wrapper, box];
    };
    const [caseLabel, caseBox] = checkbox('matchCase');
    const [wordLabel, wordBox] = checkbox('wholeWords');
    const button = (key, action) => {
        const el = make('button', { type: 'button', textContent: label(key) });
        el.dataset.searchAction = key;
        el.addEventListener('mousedown', event => event.preventDefault());
        el.addEventListener('click', action);
        return el;
    };
    const selectFirst = () => {
        if (searchKey.getState(editor.state).matches.length) editor.commands.searchCurrent();
    };
    const update = () => {
        editor.commands.setSearch({ query: find.value, caseSensitive: caseBox.checked, wholeWord: wordBox.checked });
    };
    const refresh = () => {
        const { matches, index, query } = searchKey.getState(editor.state);
        count.textContent = !query ? '' : matches.length
            ? label('matchOf').replace('{n}', index + 1).replace('{total}', matches.length) : label('noMatches');
        const none = !matches.length;
        panel.querySelectorAll('[data-search-action="previous"], [data-search-action="next"]').forEach(el => { el.disabled = none; });
        panel.querySelectorAll('[data-search-action="replace"], [data-search-action="replaceAll"]')
            .forEach(el => { el.disabled = none || !editor.isEditable; });
    };
    const close = () => {
        editor.off('transaction', refresh);
        editor.commands.clearSearch();
        panel.remove();
        record.searchPanel = null;
        editor.commands.focus();
    };
    find.addEventListener('input', update);
    caseBox.addEventListener('change', update);
    wordBox.addEventListener('change', update);
    find.addEventListener('keydown', event => {
        if (event.key === 'Enter') {
            event.preventDefault();
            if (event.shiftKey) editor.commands.searchPrevious(); else editor.commands.searchNext();
        }
    });
    replace.addEventListener('keydown', event => {
        if (event.key === 'Enter') { event.preventDefault(); editor.commands.replaceCurrent(replace.value); selectFirst(); }
    });
    panel.addEventListener('keydown', event => {
        if (event.key === 'Escape') { event.preventDefault(); event.stopPropagation(); close(); }
    });
    const findRow = make('div', { className: 'z-tiptap-search-row' });
    findRow.append(find, count, button('previous', () => editor.commands.searchPrevious()),
        button('next', () => editor.commands.searchNext()));
    const replaceRow = make('div', { className: 'z-tiptap-search-row' });
    replaceRow.append(replace,
        button('replace', () => { editor.commands.replaceCurrent(replace.value); selectFirst(); }),
        button('replaceAll', () => editor.commands.replaceAll(replace.value)),
        caseLabel, wordLabel, button('close', close));
    panel.append(findRow, replaceRow);
    editor.on('transaction', refresh);
    (record.panel || record.toolbar).after(panel);
    record.searchPanel = panel;
    // Start with the selected text, like most editors.
    const { from, to, empty } = editor.state.selection;
    if (!empty) find.value = editor.state.doc.textBetween(from, to, ' ').slice(0, 200);
    update();
    refresh();
    find.focus();
    find.select();
}
