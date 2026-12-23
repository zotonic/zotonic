// Tests for the HTML kept from older content, list styles, table properties,
// find and replace, the source code view, the menu bar and the right-click menu.
import { test } from 'node:test';
import assert from 'node:assert/strict';
import { readFile } from 'node:fs/promises';
import { JSDOM } from 'jsdom';
import { cleanPaste, exportHTML } from '../content.js';
import { formatHTML } from '../source-view.js';

const bundle = await readFile(new URL('../../../lib/js/zotonic-editor-tiptap.js', import.meta.url), 'utf8');
const profilesTemplate = await readFile(new URL('../../../templates/_editor_tiptap_profiles.tpl', import.meta.url), 'utf8');
const profilesScript = profilesTemplate.replace(/{#[\s\S]*?#}/g, '').replace(/{%\s*(?:block \w+|endblock)\s*%}/g, '');
const parsing = new JSDOM('');
globalThis.document = parsing.window.document;
globalThis.NodeFilter = parsing.window.NodeFilter;
if (typeof globalThis.navigator === 'undefined') {
    globalThis.navigator = parsing.window.navigator;
}

// Compares HTML regardless of attribute order and style punctuation.
function normalize(html) {
    const template = parsing.window.document.createElement('template');
    template.innerHTML = html;
    for (const el of template.content.querySelectorAll('*')) {
        const attributes = [...el.attributes].map(attr => [attr.name,
            attr.name === 'style' ? attr.value.replace(/\s+/g, '').replace(/;$/, '') : attr.value]).sort();
        for (const [name] of attributes) el.removeAttribute(name);
        for (const [name, value] of attributes) el.setAttribute(name, value);
    }
    return template.innerHTML;
}

function page(content = '<p>Hello world</p>', profile = 'advanced', extra = {}) {
    const dom = new JSDOM('<form id="form"><textarea id="body" name="body" class="z_editor-init"></textarea></form>', {
        url: 'https://example.test/admin/edit/1', pretendToBeVisual: true, runScripts: 'outside-only'
    });
    const { window } = dom;
    window.scrollTo = () => {};
    window.HTMLElement.prototype.getClientRects = function() { return this.hidden || this.closest('[hidden]') ? [] : [{ top: 0, bottom: 100 }]; };
    window.HTMLElement.prototype.getBoundingClientRect = () => ({ top: 0, bottom: 100, left: 0, right: 400, width: 400, height: 100 });
    window.Range.prototype.getClientRects = () => [];
    window.Range.prototype.getBoundingClientRect = () => ({ top: 0, bottom: 0, left: 0, right: 0 });
    window.document.querySelector('#body').value = content;
    const opened = [];
    window.z_event = () => {};
    window.z_notify = () => {};
    window.open = (...args) => opened.push(args);
    window.document.body.dataset.editorProfile = profile;
    window.eval(profilesScript);
    Object.assign(window.z_editor_tiptap_config[profile], extra);
    window.eval(bundle);
    window.z_editor.configure({ labels: { matchOf: '{n} of {total}' } });
    window.z_editor.init();
    const editor = window.z_editor.get('body');
    const $ = selector => window.document.querySelector(selector);
    return { window, editor, $, opened, html: () => exportHTML(editor), close: () => { window.z_editor.remove(); window.close(); } };
}

test('HTML from older content survives loading and saving', () => {
    const cases = [
        '<div class="intro"><p>One</p><p>Two</p></div>',
        '<div class="note-box">Only text</div>',
        '<section id="s1"><h2>Title</h2><p>Text</p></section>',
        '<article><header><p>Head</p></header><footer><p>Foot</p></footer></article>',
        '<p>Read <small>the small print</small>, <cite>a book</cite> and <abbr title="HyperText">HTML</abbr>.</p>',
        '<p><span class="highlight">marked</span> and <kbd>Ctrl</kbd> and <q>quote</q></p>',
        '<p><del>old</del> <ins>new</ins></p>',
        '<dl><dt>Hen</dt><dd>A female chicken</dd></dl>',
        '<pre>  keep   spaces\n  here</pre>',
        '<video controls="" poster="/poster.jpg"><source src="/hen.mp4" type="video/mp4"></video>',
        '<audio controls="" src="/cluck.mp3"></audio>'
    ];
    for (const html of cases) {
        const p = page(html);
        try {
            assert.equal(normalize(p.html()), normalize(html), html);
        } finally { p.close(); }
    }
});

test('a span with only bold styling is not kept as a span; unknown styles are', () => {
    const p = page('<p><span style="font-weight: bold">bold</span> <span style="color: red">red</span></p>');
    try {
        assert.equal(normalize(p.html()), normalize('<p><strong>bold</strong> <span style="color: red">red</span></p>'));
    } finally { p.close(); }
});

test('pre with code stays a code block, javascript URLs in media are dropped', () => {
    const p = page('<pre><code class="language-erlang">ok.</code></pre><video src="javascript:alert(1)" controls=""></video>');
    try {
        assert.equal(p.html(), '<pre><code class="language-erlang">ok.</code></pre><video controls=""></video>');
    } finally { p.close(); }
});

test('table attributes and captions are kept', () => {
    const html = '<table border="1" cellpadding="4" width="100%" class="table"><caption>Eggs a year</caption><tbody>'
        + '<tr><th><p>Breed</p></th><th><p>Eggs</p></th></tr>'
        + '<tr><td valign="top"><p>Leghorn</p></td><td><p>280</p></td></tr></tbody></table>';
    const p = page(html);
    try {
        const saved = new parsing.window.DOMParser().parseFromString(p.html(), 'text/html');
        const table = saved.querySelector('table');
        for (const [name, value] of [['border', '1'], ['cellpadding', '4'], ['width', '100%'], ['class', 'table']]) {
            assert.equal(table.getAttribute(name), value, name);
        }
        assert.equal(table.firstElementChild.outerHTML, '<caption>Eggs a year</caption>');
        assert.equal(saved.querySelector('td').getAttribute('valign'), 'top');
        assert.equal(p.$('.z-tiptap caption').textContent, 'Eggs a year');
    } finally { p.close(); }
});

test('table properties change the table, without a Zotonic dialog a panel is used', () => {
    const p = page('<p>x</p>');
    try {
        p.editor.commands.insertTable({ rows: 2, cols: 2, withHeaderRow: true });
        p.$('.z-tiptap-toolbar [data-command="table"]').click();
        p.$('.z-tiptap-menu [data-command="tableProperties"]').click();
        const panel = p.$('.z-tiptap-properties-panel');
        assert.ok(panel);
        panel.querySelector('[id$="-border"]').value = '1';
        panel.querySelector('[id$="-caption"]').value = 'Breeds';
        panel.querySelector('[id$="-header"]').checked = false;
        [...panel.querySelectorAll('button')].find(button => button.textContent === 'ok').click();
        const html = p.html();
        assert.match(html, /<table border="1"[^>]*><caption>Breeds<\/caption>/);
        assert.doesNotMatch(html, /<th/);
        assert.equal(p.$('.z-tiptap-properties-panel'), null);
    } finally { p.close(); }
});

test('table menu offers rows and columns before and after', () => {
    const p = page('<p>x</p>');
    try {
        const button = p.$('.z-tiptap-toolbar [data-command="table"]');
        assert.ok(button.querySelector('svg'));
        button.click();
        const options = [...p.$('.z-tiptap-menu').querySelectorAll('[data-command]')].map(item => item.dataset.command);
        button.click();
        for (const value of ['addRowBefore', 'addRowAfter', 'addColumnBefore', 'addColumnAfter', 'cellProperties', 'tableProperties']) {
            assert.ok(options.includes(value), value);
        }
        p.editor.commands.insertTable({ rows: 2, cols: 2, withHeaderRow: false });
        p.editor.chain().focus().addColumnBefore().run();
        assert.equal((p.html().match(/<td/g) || []).length, 6);
    } finally { p.close(); }
});

test('list style arrows set circle bullets and roman numbering', () => {
    const p = page('<p>One</p>');
    try {
        p.editor.commands.setTextSelection(2);
        p.$('[data-command="bulletListStyle"]').click();
        const menu = p.$('.z-tiptap-menu');
        assert.ok(menu);
        [...menu.querySelectorAll('[role="menuitemcheckbox"]')].find(item => item.textContent.includes('circle')).click();
        assert.equal(normalize(p.html()), normalize('<ul style="list-style-type: circle"><li><p>One</p></li></ul>'));
        assert.equal(p.$('.z-tiptap-menu'), null);
        p.$('[data-command="orderedListStyle"]').click();
        [...p.$('.z-tiptap-menu').querySelectorAll('[role="menuitemcheckbox"]')].find(item => item.textContent.includes('upperRoman')).click();
        assert.equal(p.html(), '<ol type="I"><li><p>One</p></li></ol>');
    } finally { p.close(); }
});

test('find and replace highlights matches and replaces them', () => {
    const p = page('<p>Chickens like chickens. A chicken.</p>');
    try {
        p.$('[data-command="more"]').click();
        p.$('.z-tiptap-menu [data-command="search"]').click();
        const panel = p.$('.z-tiptap-search-panel');
        const find = panel.querySelector('.z-tiptap-search-find');
        find.value = 'chickens';
        find.dispatchEvent(new p.window.Event('input'));
        assert.equal(p.window.document.querySelectorAll('.z-tiptap-search-match').length, 2);
        assert.equal(panel.querySelector('.z-tiptap-search-count').textContent, '1 of 2');
        const word = panel.querySelectorAll('input[type="checkbox"]')[1];
        word.checked = true;
        word.dispatchEvent(new p.window.Event('change'));
        find.value = 'chicken';
        find.dispatchEvent(new p.window.Event('input'));
        assert.equal(p.window.document.querySelectorAll('.z-tiptap-search-match').length, 1);
        panel.querySelector('.z-tiptap-search-replace').value = 'hen';
        panel.querySelector('[data-search-action="replaceAll"]').click();
        assert.equal(p.html(), '<p>Chickens like chickens. A hen.</p>');
        panel.querySelector('[data-search-action="close"]').click();
        assert.equal(p.$('.z-tiptap-search-panel'), null);
        assert.equal(p.window.document.querySelectorAll('.z-tiptap-search-match').length, 0);
    } finally { p.close(); }
});

test('source code view edits the HTML and is saved, also without switching back', () => {
    const p = page('<h2>Hens</h2><p>Text</p>');
    try {
        const sourceItem = () => { p.$('[data-command="more"]').click(); return p.$('.z-tiptap-menu [data-command="source"]'); };
        sourceItem().click();
        const source = p.$('.z-tiptap-source');
        assert.equal(source.value, '<h2>Hens</h2>\n<p>Text</p>');
        assert.ok(p.$('[data-command="bold"]').disabled);
        assert.ok(!p.$('[data-command="more"]').disabled);
        assert.ok(!sourceItem().disabled);
        p.$('[data-command="more"]').click();
        source.value = '<h2>Hens</h2><p>Changed</p>';
        source.dispatchEvent(new p.window.Event('input'));
        p.window.z_editor.save();
        assert.equal(p.$('#body').value, '<h2>Hens</h2><p>Changed</p>');
        sourceItem().click();
        assert.equal(p.$('.z-tiptap-source'), null);
        assert.ok(!p.$('[data-command="bold"]').disabled);
        assert.equal(p.html(), '<h2>Hens</h2><p>Changed</p>');
    } finally { p.close(); }
});

test('source formatting puts blocks on lines but leaves pre text alone', () => {
    assert.equal(formatHTML('<ul><li><p>a</p></li></ul><pre>x</p>\n</pre><p>b</p>'),
        '<ul>\n<li><p>a</p>\n</li>\n</ul>\n<pre>x</p>\n</pre><p>b</p>');
});

test('the advanced profile has no menu bar', () => {
    const p = page('<p>Hello</p>');
    try {
        assert.equal(p.$('.z-tiptap-menubar'), null);
    } finally { p.close(); }
});

test('menu bar menus run commands, including inline code', () => {
    const p = page('<p>Hello world</p>', 'advanced', { menubar: true });
    try {
        const menus = [...p.window.document.querySelectorAll('.z-tiptap-menubar [data-menu]')].map(el => el.dataset.menu);
        assert.deepEqual(menus, ['edit', 'insert', 'format', 'table', 'tools']);
        p.editor.commands.setTextSelection({ from: 1, to: 6 });
        p.$('.z-tiptap-menubar [data-menu="format"]').click();
        const menu = p.$('.z-tiptap-menu');
        assert.equal(menu.getAttribute('aria-label'), 'format');
        menu.querySelector('[data-command="code"]').click();
        assert.equal(p.html(), '<p><code>Hello</code> world</p>');
        // Submenus open with a click.
        p.$('.z-tiptap-menubar [data-menu="format"]').click();
        const headings = [...p.$('.z-tiptap-menu').querySelectorAll('[aria-haspopup="menu"]')].find(el => el.textContent.includes('headings'));
        headings.click();
        p.$('.z-tiptap-submenu [data-command="h2"]').click();
        assert.equal(p.html(), '<h2><code>Hello</code> world</h2>');
    } finally { p.close(); }
});

test('a click next to an open menu only closes it', () => {
    const p = page('<p>Hello</p>', 'advanced', { menubar: true });
    try {
        p.$('.z-tiptap-menubar [data-menu="edit"]').click();
        assert.ok(p.$('.z-tiptap-menu'));
        const target = p.$('[data-command="bold"]');
        let clicked = false;
        target.addEventListener('click', () => { clicked = true; });
        target.dispatchEvent(new p.window.MouseEvent('pointerdown', { bubbles: true, cancelable: true }));
        target.dispatchEvent(new p.window.MouseEvent('click', { bubbles: true, cancelable: true }));
        assert.equal(p.$('.z-tiptap-menu'), null);
        assert.equal(clicked, false);
    } finally { p.close(); }
});

test('right-click menu offers link and table actions; Shift keeps the browser menu', () => {
    const p = page('<p>Go <a href="https://example.test/hen">here</a></p>');
    try {
        p.editor.commands.setTextSelection(6);
        const event = new p.window.MouseEvent('contextmenu', { bubbles: true, cancelable: true, shiftKey: true });
        p.editor.view.dom.dispatchEvent(event);
        assert.equal(p.$('.z-tiptap-menu'), null);
        p.editor.view.dom.dispatchEvent(new p.window.MouseEvent('contextmenu', { bubbles: true, cancelable: true }));
        const items = [...p.$('.z-tiptap-menu').querySelectorAll('[role="menuitem"]')].map(el => el.textContent);
        assert.deepEqual(items, ['link', 'openLink', 'unlink', 'zlink', 'zmedia']);
        [...p.$('.z-tiptap-menu').querySelectorAll('[role="menuitem"]')][1].click();
        assert.deepEqual(p.opened, [['https://example.test/hen', '_blank', 'noopener']]);
    } finally { p.close(); }
});

test('the normal profile has no menu bar, right-click menu or list arrows', () => {
    const p = page('<p>Hello</p>', 'normal');
    try {
        assert.equal(p.$('.z-tiptap-menubar'), null);
        assert.equal(p.$('[data-command="bulletListStyle"]'), null);
        p.editor.view.dom.dispatchEvent(new p.window.MouseEvent('contextmenu', { bubbles: true, cancelable: true }));
        assert.equal(p.$('.z-tiptap-menu'), null);
    } finally { p.close(); }
});

test('pasted layout divs become paragraphs or are unwrapped', () => {
    assert.equal(cleanPaste('<div class="x">Text</div><section><div><p>Para</p></div></section>'), '<p>Text</p><p>Para</p>');
});

test('alignment buttons next to each other become one dropdown', () => {
    const p = page('<p>Hen</p>');
    try {
        for (const name of ['alignLeft', 'alignCenter', 'alignRight']) {
            assert.equal(p.$(`.z-tiptap-toolbar > [data-command="${name}"]`), null, name);
        }
        const button = p.$('.z-tiptap-toolbar [data-command="align"]');
        assert.equal(button.title, 'alignment: alignLeft');
        p.editor.commands.setTextSelection(2);
        button.click();
        const items = [...p.$('.z-tiptap-menu').querySelectorAll('[role="menuitemcheckbox"]')];
        assert.deepEqual(items.map(item => item.dataset.command), ['alignLeft', 'alignCenter', 'alignRight']);
        assert.equal(items[0].getAttribute('aria-checked'), 'true');
        items[1].click();
        assert.equal(p.html(), '<p style="text-align: center;">Hen</p>');
        assert.equal(button.title, 'alignment: alignCenter');
        assert.equal(button.getAttribute('aria-expanded'), 'false');
    } finally { p.close(); }
});

test('default desktop and default small device toolbars', async () => {
    const { groupAlign } = await import('../toolbar.js');
    assert.deepEqual(groupAlign(['bold', 'alignLeft', 'alignCenter', '|', 'alignRight', 'align']),
        ['bold', { align: ['alignLeft', 'alignCenter'] }, '|', { align: ['alignRight'] }, { align: ['alignLeft', 'alignCenter', 'alignRight'] }]);
    const p = page('<p>Hen</p>');
    try {
        const shown = selector => [...p.$(selector).querySelectorAll('[data-command]')].map(el => el.dataset.command)
            .filter(name => !name.endsWith('Style'));
        const desktop = '.z-tiptap-toolbar.is-desktop';
        const small = '.z-tiptap-toolbar.is-small';
        assert.equal(p.$(desktop).hidden, false);
        assert.equal(p.$(small).hidden, true);
        assert.deepEqual(shown(desktop), ['undo', 'redo', 'format', 'bold', 'italic', 'underline', 'strike',
            'bulletList', 'orderedList', 'align', 'link', 'zmedia', 'table', 'fullscreen', 'more']);
        p.editor.commands.setTextSelection(2);
        p.$(`${desktop} [data-command="more"]`).click();
        assert.deepEqual([...p.$('.z-tiptap-menu').querySelectorAll('[data-command]')].map(el => el.dataset.command),
            ['outdent', 'indent', 'zlink', 'unlink', 'ltr', 'rtl', 'horizontalRule', 'hardBreak', 'removeFormat', 'search', 'source']);
        p.$('.z-tiptap-menu [data-command="horizontalRule"]').click();
        assert.match(p.html(), /<hr>/);

        p.$('.z-tiptap-toolbars').useSmall(true);
        assert.equal(p.$(desktop).hidden, true);
        assert.equal(p.$(small).hidden, false);
        assert.deepEqual(shown(small), ['undo', 'redo', 'format', 'bold', 'italic',
            'bulletList', 'orderedList', 'link', 'zmedia', 'insert', 'fullscreen', 'more']);
        p.$(`${small} [data-command="insert"]`).click();
        assert.deepEqual([...p.$('.z-tiptap-menu').querySelectorAll('[data-command]')].map(el => el.dataset.command),
            ['insertTable', 'horizontalRule', 'hardBreak']);
        p.$(`${small} [data-command="more"]`).click();
        const more = p.$('.z-tiptap-menu');
        assert.deepEqual([...more.querySelectorAll(':scope > * > [data-command], :scope > [data-command]')].map(el => el.dataset.command),
            ['underline', 'strike', 'outdent', 'indent', 'zlink', 'removeFormat', 'search', 'source']);
        [...more.querySelectorAll('[aria-haspopup="menu"]')].find(el => el.textContent.includes('align')).click();
        p.$('.z-tiptap-submenu [data-command="alignCenter"]').click();
        assert.match(p.html(), /text-align: center/);
    } finally { p.close(); }
});

test('the Paragraph dropdown has all headings, inline styles and a Blocks submenu', () => {
    const p = page('<p>Hen and chicken</p>');
    try {
        const button = p.$('.z-tiptap-toolbar [data-command="format"]');
        assert.equal(button.textContent, 'paragraph');
        p.editor.commands.setTextSelection({ from: 1, to: 4 });
        button.click();
        const menu = p.$('.z-tiptap-menu');
        const commandsShown = [...menu.querySelectorAll(':scope [data-command]')].map(el => el.dataset.command);
        assert.deepEqual(commandsShown, ['paragraph', 'h1', 'h2', 'h3', 'h4', 'h5', 'h6', 'superscript', 'subscript']);
        assert.equal(menu.querySelector('[data-command="paragraph"]').getAttribute('aria-checked'), 'true');
        [...menu.querySelectorAll('[aria-haspopup="menu"]')].find(el => el.textContent.includes('blocks')).click();
        p.$('.z-tiptap-submenu [data-command="small"]').click();
        assert.equal(p.html(), '<p><small>Hen</small> and chicken</p>');
        button.click();
        p.$('.z-tiptap-menu [data-command="h3"]').click();
        assert.equal(p.html(), '<h3><small>Hen</small> and chicken</h3>');
        assert.equal(button.textContent, 'h3');
        button.click();
        const blocks = [...p.$('.z-tiptap-menu').querySelectorAll('[aria-haspopup="menu"]')].find(el => el.textContent.includes('blocks'));
        blocks.click();
        assert.deepEqual([...p.$('.z-tiptap-submenu').querySelectorAll('[data-command]')].map(el => el.dataset.command),
            ['blockquote', 'codeBlock', 'aside', 'note', 'div', 'code', 'small']);
    } finally { p.close(); }
});

test('styles that are in the Paragraph dropdown are not also toolbar buttons', () => {
    for (const profile of ['normal', 'advanced']) {
        const p = page('<p>Hen</p>', profile);
        try {
            assert.ok(p.$('.z-tiptap-toolbar [data-command="format"]'), profile);
            for (const name of ['superscript', 'subscript', 'code', 'small', 'blockquote', 'codeBlock', 'aside', 'note']) {
                assert.equal(p.$(`.z-tiptap-toolbar [data-command="${name}"]`), null, `${profile}: ${name}`);
            }
        } finally { p.close(); }
    }
});

test('Div in the Blocks submenu puts paragraphs in a div and takes them out again', () => {
    const p = page('<p>One</p><p>Two</p>');
    try {
        const choose = () => {
            p.$('.z-tiptap-toolbar [data-command="format"]').click();
            [...p.$('.z-tiptap-menu').querySelectorAll('[aria-haspopup="menu"]')].find(el => el.textContent.includes('blocks')).click();
            p.$('.z-tiptap-submenu [data-command="div"]').click();
        };
        p.editor.commands.setTextSelection({ from: 2, to: 8 });
        choose();
        assert.equal(p.html(), '<div><p>One</p><p>Two</p></div>');
        p.editor.commands.setTextSelection({ from: 3, to: 9 });
        choose();
        assert.equal(p.html(), '<p>One</p><p>Two</p>');
    } finally { p.close(); }
});

test('controls that do not fit move into the More menu', () => {
    const p = page('<p>Hen</p>');
    try {
        const bar = p.$('.z-tiptap-toolbar.is-desktop');
        const children = [...bar.children];
        const more = bar.querySelector('[data-command="more"]');
        const fullscreen = bar.querySelector('[data-command="fullscreen"]');
        // jsdom has no layout: only 10 controls fit on the first line, plus full screen and More.
        for (const child of children) Object.defineProperty(child, 'offsetHeight', { configurable: true, get: () => 32 });
        for (const child of children) Object.defineProperty(child, 'offsetTop', {
            configurable: true,
            get() {
                if (this === more || this === fullscreen) return 0;
                return children.filter(other => !other.hidden).indexOf(this) >= 10 ? 40 : 0;
            }
        });
        bar.fit();
        const hidden = children.filter(child => child.hidden && !child.classList.contains('z-tiptap-separator'));
        assert.ok(hidden.length > 0);
        // Everything still visible is on the first line, and the first controls stay.
        assert.ok(children.filter(child => !child.hidden && !child.classList.contains('z-tiptap-separator'))
            .every(child => child.offsetTop === 0));
        // Undo and redo go into the menu before bold.
        assert.equal(bar.querySelector('[data-command="undo"]').hidden, true);
        assert.equal(bar.querySelector('[data-command="bold"]').hidden, false);
        assert.equal(more.hidden, false);
        assert.equal(fullscreen.hidden, false);
        p.editor.commands.setTextSelection(2);
        more.click();
        const menu = p.$('.z-tiptap-menu');
        const top = [...menu.querySelectorAll(':scope > * > [data-command], :scope > [data-command], :scope > * > [aria-haspopup], :scope > [aria-haspopup]')]
            .map(el => el.dataset.command || el.textContent.trim());
        // The hidden controls come first, then the normal More items.
        assert.equal(top[0], 'undo');
        assert.ok(top.indexOf('outdent') >= hidden.length - 1, top.join(','));
        assert.ok(top.includes('source'));
    } finally { p.close(); }
});
