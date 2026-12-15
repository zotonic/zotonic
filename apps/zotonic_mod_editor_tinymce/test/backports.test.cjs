// Use the same jsdom installation as the Tiptap editor tests.
const { test } = require('node:test');
const assert = require('node:assert/strict');
const { readFileSync } = require('node:fs');
const { join } = require('node:path');
const { JSDOM } = require('../../zotonic_mod_editor_tiptap/priv/lib-src/tiptap/node_modules/jsdom');

async function editor(t, version) {
    const { window } = new JSDOM('<!doctype html><textarea id="draft"></textarea>', {
        url: 'https://editor.test/', pretendToBeVisual: true, runScripts: 'outside-only'
    });
    t.after(() => window.close());
    window.matchMedia = () => ({ matches: false, addListener() {}, removeListener() {} });
    window.scrollTo = window.focus = () => {};
    window.Range.prototype.getBoundingClientRect = () => new window.DOMRect();
    const load = path => window.eval(readFileSync(join(__dirname, '../priv/lib/js',
        'tinymce-' + version, 'tinymce', path), 'utf8'));
    load('tinymce.min.js');
    if (version.startsWith('4')) {
        load('themes/modern/theme.min.js');
    } else {
        load('themes/silver/theme.min.js');
        load('icons/default/icons.min.js');
    }
    const plugins = ['paste', 'link', 'autosave'];
    for (const plugin of plugins) load('plugins/' + plugin + '/plugin.min.js');
    const [ed] = await window.tinymce.init({
        selector: '#draft', plugins: plugins.join(' '), convert_urls: false,
        toolbar: false, menubar: false, skin: false, content_css: false
    });
    assert.equal(window.tinymce.majorVersion + '.' + window.tinymce.minorVersion, version);
    ed.getWin().focus = () => {};
    return { ed, window };
}

for (const version of ['4.9.3', '5.10.2']) {
    test(version + ' saves the edited link, image and formatting without stale metadata', async t => {
        const { ed } = await editor(t, version);
        ed.setContent('<p><a href="/news">News</a><img src="/photo.jpg" alt="Photo"></p>');
        const link = ed.getBody().querySelector('a');
        link.setAttribute('data-mce-href', '/old');
        link.setAttribute('data-mce-style', 'text-align: left');
        link.setAttribute('style', 'text-align: right');
        ed.getBody().querySelector('img').setAttribute('data-mce-src', '/old.jpg');
        const html = ed.getContent();
        assert.match(html, /href="\/news"/);
        assert.match(html, /src="\/photo.jpg"/);
        assert.match(html, /text-align:\s*right/);
        assert.doesNotMatch(html, /data-mce-|\/old/);
    });

    test(version + ' history and raw save remove temporary nodes without changing live nodes', async t => {
        const { ed } = await editor(t, version);
        ed.setContent('<p>Before</p>');
        ed.undoManager.clear();
        ed.undoManager.add();
        const p = ed.getBody().querySelector('p');
        p.textContent = 'After';
        p.setAttribute('data-mce-selected', '1');
        const marker = p.ownerDocument.createElement('span');
        marker.setAttribute('data-mce-bogus', 'all');
        marker.textContent = 'Temporary';
        p.appendChild(marker);
        p.appendChild(p.ownerDocument.createComment('temporary\uFEFFmarker'));
        ed.undoManager.add();
        const raw = ed.getContent({format: 'raw'});
        assert.match(raw, /After/);
        assert.doesNotMatch(raw, /Temporary|temporary|data-mce-selected/);
        assert.equal(marker.parentNode, p);
        assert.equal(p.getAttribute('data-mce-selected'), '1');
        ed.undoManager.undo();
        assert.match(ed.getContent(), /Before/);
        ed.undoManager.redo();
        assert.equal(ed.getBody().textContent.trim(), 'After');
    });

    test(version + ' formatted paste survives autosave and restore', async t => {
        const { ed } = await editor(t, version);
        ed.setContent('<p>Draft</p>');
        ed.selection.select(ed.getBody().firstChild, true);
        ed.selection.collapse(false);
        ed.execCommand('mceInsertClipboardContent', false, { content: '<strong>new text</strong>' });
        assert.match(ed.getContent(), /<strong>new text<\/strong>/);
        ed.setDirty(true);
        ed.plugins.autosave.storeDraft();
        ed.setContent('<p>Other</p>');
        ed.plugins.autosave.restoreDraft();
        assert.match(ed.getContent(), /<strong>new text<\/strong>/);
        assert.doesNotMatch(ed.getContent(), /Other/);
    });

    test(version + ' selection insertion preserves links inside lists', async t => {
        const { ed } = await editor(t, version);
        ed.setContent('<ul><li>Links</li></ul>');
        ed.selection.select(ed.getBody().querySelector('li'), true);
        ed.selection.collapse(false);
        ed.selection.setContent('<a href="/news?a=1&amp;b=2">News</a> <a href="mailto:editor@example.org">Mail</a>');
        const html = ed.getContent();
        assert.match(html, /href="\/news\?a=1&amp;b=2"/);
        assert.match(html, /href="mailto:editor@example.org"/);
        assert.equal(ed.getBody().querySelectorAll('li a').length, 2);
    });

    test(version + ' notification messages are text', async t => {
        const { ed, window } = await editor(t, version);
        const label = 'Saved <b>draft</b> & notes';
        const notification = ed.notificationManager.open({ text: label, type: 'info' });
        const notice = window.document.querySelector('.mce-notification-inner, .tox-notification__body');
        assert.equal(notice.textContent, label);
        assert.equal(notice.querySelector('b'), null);
        notification.text('Updated <i>draft</i>');
        assert.equal(notice.textContent, 'Updated <i>draft</i>');
    });

    test(version + ' confirmation messages are text', async t => {
        const { ed, window } = await editor(t, version);
        const label = 'Confirm <b>draft</b>';
        ed.windowManager.confirm(label, () => {});
        const dialog = window.document.querySelector('[role="alertdialog"], .tox-dialog');
        assert.ok(dialog.textContent.includes(label));
        assert.equal(dialog.querySelector('b'), null);
    });

    test(version + ' alert messages are text', async t => {
        const { ed, window } = await editor(t, version);
        const label = 'Review <b>draft</b>';
        ed.windowManager.alert(label);
        const dialog = window.document.querySelector('[role="alertdialog"], .tox-dialog');
        assert.ok(dialog.textContent.includes(label));
        assert.equal(dialog.querySelector('b'), null);
    });
}
