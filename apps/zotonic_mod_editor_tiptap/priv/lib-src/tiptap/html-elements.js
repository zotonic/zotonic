// Copyright 2026 Zotonic. Apache-2.0.
//
// Schema for HTML that older (TinyMCE) content uses but Tiptap's own extensions
// do not know. Without these nodes and marks, opening and saving such content
// would silently drop the elements. Everything here uses Tiptap's public
// Node/Mark API only, so Tiptap can be upgraded independently.
import { Node, Mark, mergeAttributes } from '@tiptap/core';
import { safeUrl } from './content.js';

// Attributes kept on every element defined here.
const KEPT = ['class', 'style', 'id', 'title', 'lang', 'dir', 'role'];

function keptAttributes(extra = []) {
    const attributes = {};
    for (const name of [...KEPT, ...extra]) {
        attributes[name] = { default: null, parseHTML: el => el.getAttribute(name) };
    }
    return attributes;
}

// Children that make a <div> a container of blocks instead of a text block.
const BLOCK_CHILD = 'address,article,aside,blockquote,dl,div,figure,footer,form,h1,h2,h3,h4,h5,h6,'
    + 'header,hr,img,nav,ol,p,pre,section,table,ul,video,audio';

function hasBlockChildren(el) {
    return [...el.children].some(child => child.matches(BLOCK_CHILD));
}

// <div>, <section> etc. holding blocks. Priority below the admonition (div.admonition).
function container(tag) {
    return Node.create({
        name: `html_${tag}`,
        group: 'block',
        content: 'block+',
        defining: true,
        priority: 10,
        addAttributes: () => keptAttributes(),
        parseHTML: () => [{ tag, priority: 10, getAttrs: el => tag !== 'div' || hasBlockChildren(el) ? null : false }],
        renderHTML: ({ HTMLAttributes }) => [tag, HTMLAttributes, 0]
    });
}

// A <div> with only text: kept as a text block, so it is not wrapped in a paragraph.
const TextDiv = Node.create({
    name: 'html_div_text',
    group: 'block',
    content: 'inline*',
    priority: 10,
    addAttributes: () => keptAttributes(),
    parseHTML: () => [{ tag: 'div', priority: 11, getAttrs: el => hasBlockChildren(el) || el.classList.contains('admonition') ? false : null }],
    renderHTML: ({ HTMLAttributes }) => ['div', HTMLAttributes, 0]
});

// <pre> without <code> stays <pre>; <pre><code> remains a code block.
const Pre = Node.create({
    name: 'html_pre',
    group: 'block',
    content: 'inline*',
    whitespace: 'pre',
    defining: true,
    addAttributes: () => keptAttributes(),
    parseHTML: () => [{ tag: 'pre', priority: 60, preserveWhitespace: 'full',
        getAttrs: el => el.querySelector(':scope > code') ? false : null }],
    renderHTML: ({ HTMLAttributes }) => ['pre', HTMLAttributes, 0]
});

// Definition lists.
const DefinitionList = Node.create({
    name: 'html_dl',
    group: 'block',
    content: '(html_dt | html_dd)+',
    addAttributes: () => keptAttributes(),
    parseHTML: () => [{ tag: 'dl' }],
    renderHTML: ({ HTMLAttributes }) => ['dl', HTMLAttributes, 0]
});
const DefinitionTerm = Node.create({
    name: 'html_dt',
    content: 'inline*',
    defining: true,
    addAttributes: () => keptAttributes(),
    parseHTML: () => [{ tag: 'dt' }],
    renderHTML: ({ HTMLAttributes }) => ['dt', HTMLAttributes, 0]
});
const DefinitionDescription = Node.create({
    name: 'html_dd',
    content: 'inline*',
    defining: true,
    addAttributes: () => keptAttributes(),
    parseHTML: () => [{ tag: 'dd' }],
    renderHTML: ({ HTMLAttributes }) => ['dd', HTMLAttributes, 0]
});

// <audio> and <video>, with their <source> children. Shown with controls in the editor.
function media(tag) {
    const booleans = ['controls', 'autoplay', 'loop', 'muted', 'playsinline'];
    return Node.create({
        name: `html_${tag}`,
        group: 'block',
        atom: true,
        draggable: true,
        selectable: true,
        addAttributes() {
            const attributes = keptAttributes(['preload', 'width', 'height']);
            attributes.src = { default: null, parseHTML: el => safeUrl(el.getAttribute('src'), true) || null };
            attributes.poster = { default: null, parseHTML: el => safeUrl(el.getAttribute('poster'), true) || null };
            for (const name of booleans) {
                attributes[name] = {
                    default: false,
                    parseHTML: el => el.hasAttribute(name),
                    renderHTML: attrs => attrs[name] ? { [name]: '' } : {}
                };
            }
            attributes.sources = {
                default: [],
                parseHTML: el => [...el.querySelectorAll(':scope > source')]
                    .map(source => ({ src: safeUrl(source.getAttribute('src'), true), type: source.getAttribute('type') || null }))
                    .filter(source => source.src),
                renderHTML: () => ({})
            };
            return attributes;
        },
        parseHTML: () => [{ tag }],
        renderHTML: ({ node, HTMLAttributes }) => [tag, mergeAttributes(HTMLAttributes),
            ...node.attrs.sources.map(source => ['source', source.type ? source : { src: source.src }])]
    });
}

function inlineMark(tag, extra = [], options = {}) {
    return Mark.create({
        name: `html_${tag}`,
        excludes: '',
        addAttributes: () => keptAttributes(extra),
        parseHTML: () => [{ tag, priority: options.priority || 50 }],
        renderHTML: ({ HTMLAttributes }) => [tag, HTMLAttributes, 0]
    });
}

// Styles handled by Tiptap's own marks; a <span> with only these is not kept as a span.
const MARK_STYLES = ['font-weight', 'font-style', 'text-decoration', 'text-decoration-line'];

const Span = Mark.create({
    name: 'html_span',
    excludes: '',
    priority: 40,
    addAttributes() {
        const attributes = keptAttributes();
        attributes.style = {
            default: null,
            parseHTML: el => {
                const style = el.style;
                const kept = [...Array(style.length).keys()].map(i => style.item(i))
                    .filter(name => !MARK_STYLES.includes(name))
                    .map(name => `${name}: ${style.getPropertyValue(name)}`).join('; ');
                return kept || null;
            }
        };
        return attributes;
    },
    parseHTML: () => [{
        tag: 'span',
        getAttrs: el => {
            const hasOther = KEPT.some(name => name !== 'style' && el.hasAttribute(name));
            const style = [...Array(el.style.length).keys()].map(i => el.style.item(i));
            return hasOther || style.some(name => !MARK_STYLES.includes(name)) ? null : false;
        }
    }],
    renderHTML: ({ HTMLAttributes }) => ['span', HTMLAttributes, 0]
});

// Small is a command too, so it can be offered in the Format menu.
const Small = inlineMark('small');
const SmallWithCommands = Small.extend({
    addCommands() {
        return { toggleSmall: () => ({ commands }) => commands.toggleMark(this.name) };
    }
});

export function htmlElements() {
    return [
        ...['div', 'section', 'article', 'header', 'footer', 'nav', 'address'].map(container),
        TextDiv, Pre,
        DefinitionList, DefinitionTerm, DefinitionDescription,
        media('audio'), media('video'),
        Span, SmallWithCommands,
        inlineMark('cite'), inlineMark('abbr'), inlineMark('dfn'), inlineMark('q', ['cite']),
        inlineMark('kbd'), inlineMark('samp'), inlineMark('var'), inlineMark('big'), inlineMark('tt'),
        inlineMark('bdo'), inlineMark('ins', ['cite', 'datetime']),
        // Keep <del> as <del>; Tiptap's strike would turn it into <s>.
        inlineMark('del', ['cite', 'datetime'], { priority: 60 })
    ];
}
