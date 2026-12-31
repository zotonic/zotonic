// Copyright 2026 Marc Worrell. Apache-2.0.

export function safeUrl(value, image = false) {
    const url = String(value || '').trim();
    const normalized = url.replace(/[\u0000-\u0020\u007f]/g, '');
    if (!normalized || /^(?:https?:|\/|#|\?|\.\/|\.\.\/)/i.test(normalized)) return url;
    if (!image && /^(?:mailto:|tel:)/i.test(normalized)) return url;
    return /^[^:/?#]+(?:[/?#]|$)/.test(normalized) ? url : '';
}

export function mediaOptions(value) {
    const options = typeof value === 'string' ? JSON.parse(value) : value;
    if (!options || typeof options !== 'object' || Array.isArray(options)) {
        throw new Error('Invalid Zotonic media options');
    }
    return options;
}

export function importHTML(html) {
    const template = document.createElement('template');
    template.innerHTML = html;
    const walker = document.createTreeWalker(template.content, NodeFilter.SHOW_COMMENT);
    const comments = [];
    while (walker.nextNode()) comments.push(walker.currentNode);
    for (const comment of comments) {
        const match = comment.data.match(/^\s*z-media\s+(\d+)\s+([\s\S]+?)\s*$/);
        if (!match) continue;
        const img = document.createElement('img');
        img.setAttribute('data-zmedia-id', match[1]);
        img.setAttribute('data-zmedia-opts', JSON.stringify(mediaOptions(match[2])));
        comment.replaceWith(img);
    }
    // The schema keeps a table's caption as text in an attribute (see table-properties.js).
    for (const caption of template.content.querySelectorAll('table > caption')) {
        const text = caption.textContent.trim();
        if (text) caption.parentElement.setAttribute('data-caption', text);
        caption.remove();
    }
    return template.innerHTML;
}

export function exportHTML(editor) {
    const template = document.createElement('template');
    template.innerHTML = editor.getHTML();
    for (const img of template.content.querySelectorAll('img[data-zmedia-id]')) {
        const id = img.getAttribute('data-zmedia-id');
        const options = JSON.stringify(mediaOptions(img.getAttribute('data-zmedia-opts')))
            .replace(/-/g, '\\u002d');
        img.replaceWith(document.createComment(` z-media ${id} ${options} `));
    }
    for (const table of template.content.querySelectorAll('table[data-caption]')) {
        const caption = document.createElement('caption');
        caption.textContent = table.getAttribute('data-caption');
        table.removeAttribute('data-caption');
        table.prepend(caption);
    }
    return template.innerHTML;
}

// Office lists often consist of styled paragraphs, not semantic HTML lists.
// Reconstruct their structure before the schema discards the mso-list metadata.
export function cleanPaste(html) {
    const template = document.createElement('template');
    template.innerHTML = html;
    let stack = [];
    let previous = null;
    let listId = null;
    for (const paragraph of [...template.content.querySelectorAll('p')]) {
        const info = (paragraph.getAttribute('style') || '').match(/mso-list:\s*(l\d+)\s+level(\d+)/i);
        if (!info) { stack = []; previous = null; continue; }
        if (paragraph.previousElementSibling !== previous || info[1] !== listId) stack = [];
        listId = info[1];
        const marker = paragraph.querySelector('[style*="mso-list:Ignore"], [style*="mso-list: Ignore"]');
        const markerText = marker?.textContent.trim() || paragraph.textContent.trim().split(/\s/)[0];
        const ordered = /^(?:\d+|[a-z]+)[.)]$/i.test(markerText);
        const depth = Math.max(1, Math.min(Number(info[2]), stack.length + 1));
        stack = stack.slice(0, depth);
        if (stack[depth - 1]?.localName !== (ordered ? 'ol' : 'ul')) stack = stack.slice(0, depth - 1);
        if (stack.length < depth) {
            const list = document.createElement(ordered ? 'ol' : 'ul');
            const start = parseInt(markerText, 10);
            if (ordered && start > 1) list.setAttribute('start', start);
            if (depth > 1) stack[depth - 2].lastElementChild.append(list);
            else paragraph.before(list);
            stack.push(list);
        }
        marker?.remove();
        const item = document.createElement('li');
        item.append(...paragraph.childNodes);
        stack[depth - 1].append(item);
        previous = stack[0];
        paragraph.remove();
    }
    // Tiptap reads the language from <code>, while some highlighters put it on <pre>.
    for (const code of template.content.querySelectorAll('code')) {
        const classes = [...code.classList,
            ...(code.parentElement?.localName === 'pre' ? code.parentElement.classList : [])];
        const language = classes.find(value => value.startsWith('language-') && value.length > 9);
        if (language) code.setAttribute('class', language);
    }
    // Pasted layout elements from web pages: a <div> of text becomes a paragraph,
    // other layout wrappers are left out (their content stays).
    for (const el of [...template.content.querySelectorAll('div, section, article, header, footer, nav, main')].reverse()) {
        if (el.localName === 'div' && el.classList.contains('admonition')) continue;
        const blocks = [...el.children].some(child => child.matches('address,article,aside,blockquote,dl,div,figure,footer,'
            + 'h1,h2,h3,h4,h5,h6,header,hr,img,nav,ol,p,pre,section,table,ul,video,audio,main'));
        if (el.localName === 'div' && !blocks) {
            const paragraph = document.createElement('p');
            for (const attr of el.attributes) paragraph.setAttribute(attr.name, attr.value);
            paragraph.append(...el.childNodes);
            el.replaceWith(paragraph);
        } else el.replaceWith(...el.childNodes);
    }
    for (const el of template.content.querySelectorAll('[class], [style], [id]')) {
        const semanticClasses = ['div', 'aside'].includes(el.localName) && el.classList.contains('admonition')
            ? [...el.classList].filter(value => ['admonition', 'note', 'warning', 'tip', 'important',
                'caution', 'danger', 'error', 'hint', 'attention', 'external-module'].includes(value))
            : el.localName === 'p' && el.classList.contains('admonition-title') && el.closest('.admonition')
                ? ['admonition-title'] : [];
        const language = el.localName === 'code'
            ? [...el.classList].find(value => value.startsWith('language-') && value.length > 9) : null;
        el.removeAttribute('class');
        if (semanticClasses.length) el.setAttribute('class', semanticClasses.join(' '));
        if (language) el.setAttribute('class', language);
        el.removeAttribute('id');
        // Keep semantic emphasis/alignment for the schema, discard Office typography.
        const style = el.style;
        const kept = ['font-weight', 'font-style', 'text-decoration', 'text-align']
            .map(key => style.getPropertyValue(key) ? `${key}:${style.getPropertyValue(key)}` : '')
            .filter(Boolean).join(';');
        if (kept) el.setAttribute('style', kept);
        else el.removeAttribute('style');
    }
    return template.innerHTML;
}
