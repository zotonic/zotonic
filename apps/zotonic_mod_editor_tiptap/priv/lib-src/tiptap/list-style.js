// Copyright 2026 Zotonic. Apache-2.0.
//
// List styles: circle or square bullets, and a. A. i. I. numbering.
// Numbered lists use the `type` attribute that Tiptap's own OrderedList already
// has; bullet lists get a `list-style-type` style through a global attribute.
import { Extension } from '@tiptap/core';

export const BULLET_STYLES = ['', 'circle', 'square'];
export const NUMBER_STYLES = ['', 'a', 'A', 'i', 'I'];

export const ListStyle = Extension.create({
    name: 'zListStyle',
    addGlobalAttributes() {
        return [{
            types: ['bulletList'],
            attributes: {
                listStyleType: {
                    default: null,
                    parseHTML: el => el.style.listStyleType || null,
                    renderHTML: attrs => attrs.listStyleType ? { style: `list-style-type: ${attrs.listStyleType}` } : {}
                }
            }
        }];
    },
    addCommands() {
        return {
            // Makes the selection a list of this kind (when it isn't yet) with the given style.
            setListStyle: (listType, style) => ({ editor, chain }) => {
                const attrs = listType === 'orderedList' ? { type: style || null } : { listStyleType: style || null };
                const run = chain();
                if (!editor.isActive(listType)) {
                    if (listType === 'orderedList') run.toggleOrderedList();
                    else run.toggleBulletList();
                }
                return run.updateAttributes(listType, attrs).run();
            }
        };
    }
});

export function currentListStyle(editor, listType) {
    if (!editor.isActive(listType)) return null;
    const attrs = editor.getAttributes(listType);
    return (listType === 'orderedList' ? attrs.type : attrs.listStyleType) || '';
}
