// Copyright 2026 Marc Worrell. Apache-2.0.
import { Extension } from '@tiptap/core';
import { Plugin, PluginKey } from '@tiptap/pm/state';

const bookmarkKey = new PluginKey('zotonicDialogSelection');

// Map dialog selections through subsequent transactions instead of storing DOM ranges.
export const DialogSelection = Extension.create({
    name: 'zotonicDialogSelection',
    addProseMirrorPlugins() {
        return [new Plugin({
            key: bookmarkKey,
            state: {
                init: () => null,
                apply(tr, bookmark) {
                    const value = tr.getMeta(bookmarkKey);
                    return value !== undefined ? value : bookmark?.map(tr.mapping) || null;
                }
            }
        })];
    }
});

export function rememberSelection(editor) {
    editor.view.dispatch(editor.state.tr.setMeta(bookmarkKey, editor.state.selection.getBookmark()));
}

export function restoreSelection(editor) {
    const bookmark = bookmarkKey.getState(editor.state);
    if (!bookmark) return;
    editor.view.dispatch(editor.state.tr.setSelection(bookmark.resolve(editor.state.doc))
        .setMeta(bookmarkKey, null));
}
