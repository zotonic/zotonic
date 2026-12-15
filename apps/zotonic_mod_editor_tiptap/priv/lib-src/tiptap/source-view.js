// Copyright 2026 Zotonic. Apache-2.0.
//
// Source code view: shows the HTML in a textarea instead of the formatted text.
// Switching back loads the edited HTML into the editor, through the same import
// as the saved content, so the result is what would be saved.

const BLOCKS = 'p|h[1-6]|ul|ol|li|table|thead|tbody|tfoot|tr|caption|blockquote|pre|div|section|article|header|footer|nav|address|aside|figure|figcaption|dl|dt|dd|hr|audio|video';

// One block element per line; text inside <pre> is left alone.
export function formatHTML(html) {
    const parts = html.split(/(<pre[\s>][\s\S]*?<\/pre>)/i);
    return parts.map((part, i) => i % 2 ? part : part
        .replace(new RegExp(`(</(?:${BLOCKS})>|<(?:hr|br)\\b[^>]*>(?=<(?:${BLOCKS})\\b))`, 'gi'), '$1\n')
        .replace(new RegExp(`(<(?:ul|ol|table|thead|tbody|tfoot|tr|dl|blockquote|section|article|div|aside)\\b[^>]*>)(?=<(?:${BLOCKS})\\b)`, 'gi'), '$1\n')
        .replace(/<!--/g, '\n<!--').replace(/-->/g, '-->\n')
    ).join('').replace(/\n{2,}/g, '\n').trim();
}

export function toggleSource(record, { exportHTML, load, signal, label }) {
    const editor = record.editor;
    const content = record.shell.querySelector('.z-tiptap-content');
    if (record.source) {
        const source = record.source;
        record.source = null;
        if (source.changed) load(source.textarea.value);
        source.textarea.remove();
        content.hidden = false;
        editor.setEditable(source.editable, false);
        editor.view.dispatch(editor.state.tr);
        editor.commands.focus();
        return;
    }
    const textarea = document.createElement('textarea');
    textarea.className = 'z-tiptap-source';
    textarea.spellcheck = false;
    textarea.setAttribute('aria-label', label('source'));
    textarea.value = formatHTML(exportHTML(editor));
    textarea.rows = Math.min(30, Math.max(8, textarea.value.split('\n').length + 1));
    record.source = { textarea, editable: editor.isEditable, changed: false };
    textarea.readOnly = !editor.isEditable;
    textarea.addEventListener('input', () => {
        record.source.changed = true;
        signal();
    });
    content.hidden = true;
    content.after(textarea);
    // The formatting buttons don't apply to HTML: disable them while the source is shown.
    editor.setEditable(false, false);
    editor.view.dispatch(editor.state.tr);
    textarea.focus();
}

// Before saving: bring the HTML typed in the source view into the editor.
export function syncSource(record, load) {
    const source = record.source;
    if (!source?.changed) return;
    load(source.textarea.value);
    source.changed = false;
}
